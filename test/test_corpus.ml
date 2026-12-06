(* test/test_corpus.ml - the corpus-binding instrument. Licence:
   AGPL-3.0-or-later; see README.md.

   Runs the reader over every .itf.json fixture of the pinned quint-checktrace
   corpus and asserts each row's verdict. A refusal row asserts its kind and
   class, and its path or byte offset. An accepted row asserts acceptance, a
   write and a byte-stable round trip of its named values. The instrument
   recomputes the corpus digest over the enumerated set. Usage, from the
   repository root:

     opam exec -- dune exec test/test_corpus.exe -- <corpus-root>

   or with ITF_CORPUS_ROOT set. The corpus root is the quint-checktrace
   checkout at tag v0.2.0. The instrument reads the fixtures and edits
   nothing. The binding record is docs/corpus-binding.md. *)

module Reader = Itf.Reader
module Writer = Itf.Writer
module Value = Itf.Value
module Json = Itf.Json
module Json_ast = Itf.Json_ast

let corpus_digest =
  "3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc"

(* The corpus pin: the counts this instrument asserts. *)
let expected_total = 143
let expected_bound_accepted = 79
let expected_bound_refusal = 31
let expected_excluded_refusal = 32
let expected_accepted_outside = 1
let expected_ref_refusal = 63
let expected_ref_accept = 70
let expected_files = 133
let expected_root_expected = 125
let expected_hand = 8
let expected_traces = 10
let expected_exit_triple = (41, 10, 74)

(* One refusal target: a path, a byte offset or neither. *)
type target = Path of string | Offset of int

(* Every row the library refuses, keyed by fixture name. The class is the
   library's own class where the library assigns one. *)
let refusal_table :
    (string, Reader.refusal_kind * int option * target) Hashtbl.t =
  let table = Hashtbl.create 40 in
  let add name kind class_ target =
    Hashtbl.replace table name (kind, class_, target)
  in
  add "bigint-s-noncanonical" Reader.Non_decimal_integer_text None
    (Path "states/0/x/s");
  add "class10-bare-number" Reader.Bare_number (Some 10) (Path "states/0/count");
  add "class10-bigint" Reader.Non_decimal_integer_text None
    (Path "states/0/count");
  add "class10-map" Reader.Map_shape (Some 10) (Path "states/0/m/0");
  add "class10-set" Reader.Set_shape (Some 10) (Path "states/0/s");
  add "class10-tup" Reader.Tuple_shape (Some 10) (Path "states/0/t");
  add "class10-variant-tag" Reader.Bare_number (Some 10) (Path "states/0/v/tag");
  add "class13-variant-position" Reader.Ambiguous_record_shape None
    (Path "states/0/v");
  add "class9-record-hash" Reader.Record_hash_field (Some 9) (Path "states/0/r");
  add "class9-two-hash" Reader.Hash_multiple (Some 9) (Path "states/0/count");
  add "class9-unknown-hash" Reader.Hash_unknown (Some 9) (Path "states/0/count");
  add "duplicate-members" Reader.Duplicate_member (Some 2)
    (Path "states/0/count");
  add "ignored-duplicates" Reader.Duplicate_member (Some 2)
    (Path "states/0/extra/a");
  add "json-garbage" Reader.Json_syntax (Some 1) (Offset 0);
  add "json-trailing" Reader.Json_syntax (Some 1) (Offset 76);
  add "json-truncated" Reader.Json_syntax (Some 1) (Offset 28);
  add "json-top-array" Reader.Trace_shape (Some 2) (Path "");
  add "meta-top-number" Reader.Trace_shape (Some 2) (Path "#meta");
  add "meta-top-string" Reader.Trace_shape (Some 2) (Path "#meta");
  add "ordinal-noninteger" Reader.State_meta (Some 6)
    (Path "states/0/#meta/index");
  add "params-null" Reader.Params_shape (Some 8) (Path "params");
  add "params-number" Reader.Params_shape (Some 8) (Path "params");
  add "params-string" Reader.Params_shape (Some 8) (Path "params");
  add "state-meta-not-object" Reader.State_meta (Some 6) (Path "states/0/#meta");
  add "state-not-object" Reader.State_shape (Some 4) (Path "states/0");
  add "states-not-array" Reader.Trace_shape (Some 2) (Path "states");
  add "utf8-invalid" Reader.Invalid_utf8 (Some 14) (Offset 56);
  add "vars-all-empty" Reader.Vars_name (Some 15) (Path "vars/0");
  add "vars-element" Reader.Trace_shape (Some 2) (Path "vars/1");
  add "vars-empty-element" Reader.Vars_name (Some 15) (Path "vars/1");
  add "vars-empty" Reader.Vars_name (Some 15) (Path "vars");
  add "vars-not-array" Reader.Trace_shape (Some 2) (Path "vars");
  add "missing-variable" Reader.Trace_shape (Some 2) (Path "states/0/count");
  table

(* The rows the corpus records as reference refusals outside the bound
   population. The library takes its own rule on each; the assertion is the
   refusal table's row, or acceptance. *)
let excluded_table =
  [
    "bigint-chunk-range";
    "bigint-e-noncanonical";
    "bigint-empty-chunks";
    "bigint-group-count";
    "bigint-leading-zero-chunk";
    "bigint-negative-exponent";
    "bigint-negative-over-i64";
    "bigint-positive-over-i64";
    "bigint-s-negative-zero";
    "bigint-s-two-chunk";
    "bigint-sign";
    "bigint-too-wide";
    "bigint-trailing-zero-chunk";
    "bigint-width-mismatch";
    "bigint-width";
    "bigint-zero-chunk";
    "class13-int-for-record";
    "class13-list-element";
    "class13-variant-position";
    "collision-record";
    "collision-unit";
    "meta-source-absent-strict";
    "meta-source-mismatch-strict";
    "meta-source-number-strict";
    "loop-negative";
    "loop-out-of-range";
    "ordinal-duplicate";
    "ordinal-mismatch";
    "ordinal-partial";
    "params-nonempty";
    "states-empty";
    "unserializable";
  ]

(* The accepted rows whose write refuses. Each carries non-canonical integer
   text inside the {s,e,c} shape, which the reader preserves and the writer
   refuses (the deviation ledger's entry 9). *)
let write_refusal_table =
  [
    "bigint-chunk-noncanonical";
    "bigint-e-noncanonical";
    "bigint-s-negative-zero";
  ]

let failures = ref 0
let write_ok = ref 0
let write_refused = ref 0
let write_mismatch = ref 0

let fail message =
  incr failures;
  Printf.printf "MISMATCH %s\n%!" message

(* The corpus token form of a refusal kind. *)
let corpus_kind_name (kind : Reader.refusal_kind) =
  match kind with
  | Reader.Json_syntax -> "json-syntax"
  | Reader.Invalid_utf8 -> "invalid-utf8"
  | Reader.Duplicate_member -> "duplicate-member"
  | Reader.Trace_shape -> "trace-shape"
  | Reader.State_shape -> "state-shape"
  | Reader.Vars_name -> "vars-name"
  | Reader.State_meta -> "state-meta"
  | Reader.Loop_shape -> "loop-shape"
  | Reader.Params_shape -> "params-shape"
  | Reader.Param_element -> "params-element"
  | Reader.Hash_unknown -> "hash-unknown"
  | Reader.Hash_multiple -> "hash-multiple"
  | Reader.Hash_beside_member -> "hash-beside-member"
  | Reader.Record_hash_field -> "record-hash-field"
  | Reader.Ambiguous_record_shape -> "ambiguous-record-shape"
  | Reader.Bare_number -> "bare-number"
  | Reader.Set_shape -> "set-shape"
  | Reader.Tuple_shape -> "tuple-shape"
  | Reader.Map_shape -> "map-shape"
  | Reader.Unserializable_shape -> "unserializable-shape"
  | Reader.Null_value -> "null-value"
  | Reader.Non_decimal_integer_text -> "non-decimal-integer-text"
  | Reader.Non_canonical_integer_text -> "non-canonical-integer-text"
  | Reader.Structural_bigint_shape -> "structural-bigint-shape"
  | Reader.Max_depth -> "max-depth"
  | Reader.Cycle -> "cycle"

let corpus_error_name (kind : Value.error_kind) =
  match kind with
  | Value.Non_decimal_integer_text -> "non-decimal-integer-text"
  | Value.Non_canonical_integer_text -> "non-canonical-integer-text"
  | Value.Invalid_utf8 -> "invalid-utf8"
  | Value.Map_entry_not_pair -> "map-entry-not-pair"
  | Value.Duplicate_record_field -> "duplicate-record-field"
  | Value.Record_hash_field -> "record-hash-field"
  | Value.Ambiguous_record_shape -> "ambiguous-record-shape"
  | Value.Max_depth -> "max-depth"
  | Value.Cycle -> "cycle"

let rec walk dir acc =
  Array.fold_left
    (fun acc name ->
      let path = Filename.concat dir name in
      if Sys.is_directory path then walk path acc else path :: acc)
    acc (Sys.readdir dir)

let has_suffix suffix text =
  let suffix_length = String.length suffix in
  let text_length = String.length text in
  text_length >= suffix_length
  && String.sub text (text_length - suffix_length) suffix_length = suffix

let sort_strings = List.sort String.compare
let dir_of path = Filename.dirname path
let basename path = Filename.basename path

let read_file path =
  let channel = open_in_bin path in
  let length = in_channel_length channel in
  let bytes = really_input_string channel length in
  close_in channel;
  bytes

let sha256_of_file path =
  let command = "sha256sum -- " ^ Filename.quote path in
  let channel = Unix.open_process_in command in
  let line = try input_line channel with End_of_file -> "" in
  (match Unix.close_process_in channel with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith ("sha256sum failed for " ^ path));
  match String.split_on_char ' ' line with
  | hex :: _ when String.length hex = 64 -> hex
  | _ -> failwith ("sha256sum produced no digest for " ^ path)

let sha256_of_text text =
  let path = Filename.temp_file "itf-corpus-digest" ".txt" in
  let channel = open_out_bin path in
  output_string channel text;
  close_out channel;
  let digest = sha256_of_file path in
  Sys.remove path;
  digest

(* The sha256sum lines for the paths, relative to root, in byte order. *)
let digest_lines root paths =
  let relative path =
    let prefix = root ^ "/" in
    if
      String.length path > String.length prefix
      && String.sub path 0 (String.length prefix) = prefix
    then
      String.sub path (String.length prefix)
        (String.length path - String.length prefix)
    else path
  in
  let relatives = List.map relative paths in
  let command =
    Printf.sprintf "cd %s && sha256sum -- %s" (Filename.quote root)
      (String.concat " " (List.map Filename.quote relatives))
  in
  let channel = Unix.open_process_in command in
  let buffer = Buffer.create 4096 in
  (try
     while true do
       Buffer.add_string buffer (input_line channel);
       Buffer.add_char buffer '\n'
     done
   with End_of_file -> ());
  (match Unix.close_process_in channel with
  | Unix.WEXITED 0 -> ()
  | _ -> failwith "sha256sum failed over the corpus");
  sort_strings
    (List.filter
       (fun line -> line <> "")
       (String.split_on_char '\n' (Buffer.contents buffer)))

(* JSON helpers over the decoded expected-outcome documents. *)
let member key (node : Json_ast.t) =
  match node.Json_ast.node with
  | Json_ast.Object members ->
      List.find_opt (fun (member : Json_ast.member) -> member.key = key) members
  | _ -> None

let member_value key node =
  Option.map
    (fun (member : Json_ast.member) -> member.Json_ast.value)
    (member key node)

let string_field key node =
  match member_value key node with
  | Some { Json_ast.node = Json_ast.String value; _ } -> Some value
  | _ -> None

let number_field key node =
  match member_value key node with
  | Some { Json_ast.node = Json_ast.Number lexeme; _ } ->
      int_of_string_opt lexeme
  | _ -> None

let decode_expected path =
  match Json.parse (read_file path) with
  | Json.Completed tree -> tree
  | Json.Refused error ->
      failwith
        (Printf.sprintf "%s: expected outcome parse failed at byte %d" path
           error.offset)
  | Json.Stopped visit ->
      failwith
        (Printf.sprintf "%s: expected outcome parse stopped at node %d" path
           visit.Json.count)

let first_item node =
  match node.Json_ast.node with
  | Json_ast.Array (item :: _) -> Some item
  | _ -> None

(* The expected outcome's recorded trace argument. The instrument pairs an
   expected outcome with its trace by the file-name convention, and checks
   that the record agrees. *)
let trace_argument path expected =
  let invocation =
    match member_value "invocation" expected with
    | Some invocation -> Some invocation
    | None -> Option.bind (member_value "invocations" expected) first_item
  in
  let arguments =
    match invocation with
    | Some invocation -> (
        match member_value "args" invocation with
        | Some { Json_ast.node = Json_ast.Array items; _ } -> items
        | _ -> [])
    | None -> []
  in
  let rec pick = function
    | [] -> failwith (path ^ ": no trace argument")
    | { Json_ast.node = Json_ast.String argument; _ } :: rest ->
        if has_suffix ".itf.json" argument then argument else pick rest
    | _ :: rest -> pick rest
  in
  Filename.concat (dir_of path) (pick arguments)

let reference_refusal expected =
  string_field "expected_stage" expected = Some "decode"
  && number_field "expected_exit" expected = Some 2

let report_exit expected =
  match number_field "expected_exit" expected with
  | Some exit -> Some exit
  | None ->
      Option.bind (member_value "expected_report" expected) (fun report ->
          number_field "exit" report)

(* Paths compare through one normalisation: no empty segments, no @number
   occurrence suffixes. *)
let normalised_segments path =
  let strip_occurrence segment =
    match String.index_opt segment '@' with
    | None -> segment
    | Some index ->
        let tail = String.sub segment index (String.length segment - index) in
        let rest = String.sub tail 1 (String.length tail - 1) in
        if
          rest <> ""
          && String.for_all
               (fun character -> character >= '0' && character <= '9')
               rest
        then String.sub segment 0 index
        else segment
  in
  List.filter
    (fun segment -> segment <> "")
    (List.map strip_occurrence (String.split_on_char '/' path))

let normalised_path path = String.concat "/" (normalised_segments path)

let outcome_verdict = function
  | Reader.Completed _ -> "ok"
  | Reader.Refused _ -> "refused"
  | Reader.Stopped _ -> "stopped"

let refusal_fields = function
  | Reader.Refused refusal ->
      ( corpus_kind_name refusal.Reader.kind,
        Option.fold ~none:"-" ~some:string_of_int
          (Reader.class_number refusal.Reader.kind),
        Option.value ~default:"-" refusal.Reader.path,
        Option.fold ~none:"-" ~some:string_of_int refusal.Reader.offset )
  | _ -> ("-", "-", "-", "-")

(* The named state values, variable list, loop and params survive the round
   trip. Metadata and the members beyond the five are carried and compare by
   the byte-stability check below. *)
let named_equal (left : Reader.trace) (right : Reader.trace) =
  left.Reader.vars = right.Reader.vars
  && left.Reader.loop = right.Reader.loop
  && left.Reader.params = right.Reader.params
  && List.length left.Reader.states = List.length right.Reader.states
  && List.for_all2
       (fun (a : Reader.state) (b : Reader.state) ->
         List.map fst a.Reader.values = List.map fst b.Reader.values
         && List.for_all2
              (fun (name, x) (name', y) -> name = name' && Value.equal x y)
              a.Reader.values b.Reader.values)
       left.Reader.states right.Reader.states

(* The write verdict: a refusal is a recorded verdict; an accepted write must
   re-read to the same named values and re-write to the same bytes. *)
let write_verdict name trace =
  match Writer.write_trace trace with
  | Error error ->
      Printf.printf "WRITE /fixtures/%s|verdict=refused|kind=%s\n%!" name
        (corpus_error_name error.Value.kind);
      `Refused (corpus_error_name error.Value.kind)
  | Ok bytes -> (
      match Reader.read bytes with
      | Reader.Completed reread when named_equal trace reread -> (
          match Writer.write_trace reread with
          | Ok bytes_again when bytes_again = bytes ->
              Printf.printf "WRITE /fixtures/%s|verdict=ok|roundtrip=ok\n%!"
                name;
              `Ok
          | Ok _ ->
              Printf.printf
                "WRITE /fixtures/%s|verdict=ok|roundtrip=unstable\n%!" name;
              fail (name ^ ": the second write differs from the first");
              `Mismatch
          | Error error ->
              Printf.printf
                "WRITE /fixtures/%s|verdict=ok|roundtrip=refused|kind=%s\n%!"
                name
                (corpus_error_name error.Value.kind);
              fail (name ^ ": the re-read value does not write");
              `Mismatch)
      | Reader.Completed _ ->
          Printf.printf "WRITE /fixtures/%s|verdict=ok|roundtrip=mismatch\n%!"
            name;
          fail (name ^ ": the written bytes re-read to different named values");
          `Mismatch
      | Reader.Refused refusal ->
          Printf.printf
            "WRITE /fixtures/%s|verdict=ok|roundtrip=refused|kind=%s\n%!" name
            (corpus_kind_name refusal.Reader.kind);
          fail (name ^ ": the written bytes were refused on the re-read");
          `Mismatch
      | Reader.Stopped _ ->
          fail (name ^ ": the re-read stopped");
          `Mismatch)

let relative_path root path =
  let prefix = root ^ "/" in
  if
    String.length path > String.length prefix
    && String.sub path 0 (String.length prefix) = prefix
  then
    String.sub path (String.length prefix)
      (String.length path - String.length prefix)
  else path

let fixture_name path =
  let expected_path =
    Filename.chop_suffix path ".itf.json" ^ ".expected.json"
  in
  if Sys.file_exists expected_path then
    let expected = decode_expected expected_path in
    match string_field "fixture" expected with
    | Some name -> name
    | None -> Filename.remove_extension (basename path)
  else Filename.remove_extension (basename path)

(* The example rows keep their recorded populations: the refusal table covers
   rows in four populations. `missing-variable` is a reference refusal; the
   family text makes the state-coverage rule a library trace-shape refusal, so
   the library refuses it at `states/0/count` (IVF-002). *)
let bound_names =
  [
    "bigint-s-noncanonical";
    "class10-bare-number";
    "class10-bigint";
    "class10-map";
    "class10-set";
    "class10-tup";
    "class10-variant-tag";
    "class9-record-hash";
    "class9-two-hash";
    "class9-unknown-hash";
    "duplicate-members";
    "json-garbage";
    "json-trailing";
    "json-truncated";
    "json-top-array";
    "meta-top-number";
    "meta-top-string";
    "missing-variable";
    "ordinal-noninteger";
    "params-null";
    "params-number";
    "params-string";
    "state-meta-not-object";
    "state-not-object";
    "states-not-array";
    "utf8-invalid";
    "vars-all-empty";
    "vars-element";
    "vars-empty-element";
    "vars-empty";
    "vars-not-array";
  ]

let row root path =
  let relative = relative_path root path in
  let expected_path =
    Filename.chop_suffix path ".itf.json" ^ ".expected.json"
  in
  let expected =
    if Sys.file_exists expected_path then Some (decode_expected expected_path)
    else None
  in
  (match expected with
  | Some expected ->
      let recorded = basename (trace_argument expected_path expected) in
      if recorded <> basename path then
        fail
          (Printf.sprintf "%s: the expected outcome names %s" (basename path)
             recorded)
  | None -> ());
  let name = fixture_name path in
  let reference =
    match expected with
    | Some expected -> if reference_refusal expected then "refuse" else "accept"
    | None -> "accept"
  in
  let expected_population =
    if List.mem name bound_names then "bound-refusal"
    else if List.mem name excluded_table then "excluded-refusal"
    else if name = "ignored-duplicates" then "accepted-outside"
    else "bound-accepted"
  in
  let input = read_file path in
  let outcome = Reader.read input in
  let actual = outcome_verdict outcome in
  let kind, class_, path_text, offset = refusal_fields outcome in
  Printf.printf
    "ROW %s|reference=%s|population=%s|actual=%s|kind=%s|class=%s|path=%s\n%!"
    relative reference expected_population actual kind class_ path_text;
  (match Hashtbl.find_opt refusal_table name with
  | Some (want_kind, want_class, target) -> (
      match outcome with
      | Reader.Refused refusal -> (
          if refusal.Reader.kind <> want_kind then
            fail
              (Printf.sprintf "%s: kind expected %s got %s" name
                 (corpus_kind_name want_kind)
                 kind);
          if Reader.class_number refusal.Reader.kind <> want_class then
            fail
              (Printf.sprintf "%s: class expected %s got %s" name
                 (Option.fold ~none:"-" ~some:string_of_int want_class)
                 class_);
          match target with
          | Path token ->
              let actual_path = Option.value ~default:"" refusal.Reader.path in
              if normalised_path actual_path <> normalised_path token then
                fail
                  (Printf.sprintf "%s: path expected %s got %s" name token
                     actual_path)
          | Offset want ->
              if refusal.Reader.offset <> Some want then
                fail
                  (Printf.sprintf "%s: offset expected %d got %s" name want
                     offset))
      | _ -> fail (name ^ ": expected a refusal, got " ^ actual))
  | None ->
      if actual <> "ok" then fail (name ^ ": expected acceptance, got " ^ actual));
  (match (List.mem name bound_names, reference) with
  | true, "accept" -> fail (name ^ ": the bound row is not a reference refusal")
  | _ -> ());
  (match outcome with
  | Reader.Completed trace -> (
      match write_verdict name trace with
      | `Ok -> incr write_ok
      | `Refused _ ->
          incr write_refused;
          if not (List.mem name write_refusal_table) then
            fail (name ^ ": the write refusal is not in the recorded set")
      | `Mismatch ->
          incr write_mismatch;
          ())
  | _ ->
      if List.mem name write_refusal_table then
        fail (name ^ ": the write refusal record expects a refusal"));
  expected_population

let () =
  let corpus_root =
    if Array.length Sys.argv > 1 then Sys.argv.(1)
    else
      match Sys.getenv_opt "ITF_CORPUS_ROOT" with
      | Some root -> root
      | None ->
          Printf.printf
            "USAGE: test_corpus.exe <corpus-root> (or ITF_CORPUS_ROOT)\n%!";
          exit 2
  in
  let fixtures = Filename.concat corpus_root "fixtures" in
  if not (Sys.file_exists fixtures) then begin
    Printf.printf "MISMATCH %s: no fixtures directory\n%!" fixtures;
    Printf.printf "CORPUS RESULT: fail\n%!";
    exit 1
  end;
  let all_paths = walk fixtures [] in
  let itf_paths =
    sort_strings
      (List.filter (fun path -> has_suffix ".itf.json" path) all_paths)
  in
  let expected_paths =
    sort_strings
      (List.filter (fun path -> has_suffix ".expected.json" path) all_paths)
  in
  let population_counts = Hashtbl.create 4 in
  let bump table key =
    Hashtbl.replace table key
      (1 + Option.value ~default:0 (Hashtbl.find_opt table key))
  in
  List.iter
    (fun path -> bump population_counts (row corpus_root path))
    itf_paths;
  let count key =
    Option.value ~default:0 (Hashtbl.find_opt population_counts key)
  in
  let total = List.length itf_paths in
  let bound_accepted = count "bound-accepted" in
  let bound_refusal = count "bound-refusal" in
  let excluded_refusal = count "excluded-refusal" in
  let accepted_outside = count "accepted-outside" in
  Printf.printf
    "COUNTS total=%d bound-accepted=%d bound-refusal=%d excluded-refusal=%d \
     accepted-outside=%d\n\
     %!"
    total bound_accepted bound_refusal excluded_refusal accepted_outside;
  let reference_refusals =
    List.length
      (List.filter
         (fun path -> reference_refusal (decode_expected path))
         expected_paths)
  in
  let root_expected =
    List.length
      (List.filter (fun path -> dir_of path = fixtures) expected_paths)
  in
  let hand =
    List.length
      (List.filter
         (fun path -> has_suffix "hand-verified" (dir_of path))
         itf_paths)
  in
  let traces =
    List.length
      (List.filter (fun path -> has_suffix "/traces" (dir_of path)) itf_paths)
  in
  Printf.printf
    "REFERENCE ref-refusal=%d ref-accept=%d expected-files=%d root-expected=%d \
     hand=%d traces=%d\n\
     %!"
    reference_refusals
    (List.length expected_paths - reference_refusals)
    (List.length expected_paths)
    root_expected hand traces;
  let exits = Hashtbl.create 3 in
  List.iter
    (fun path ->
      if dir_of path = fixtures then
        match report_exit (decode_expected path) with
        | Some exit when exit = 0 || exit = 1 || exit = 2 ->
            bump exits (string_of_int exit)
        | _ -> ())
    expected_paths;
  let exit_count key = Option.value ~default:0 (Hashtbl.find_opt exits key) in
  Printf.printf "EXIT-TRIPLE e0=%d e1=%d e2=%d\n%!" (exit_count "0")
    (exit_count "1") (exit_count "2");
  let derived =
    sha256_of_text
      (String.concat "\n" (digest_lines corpus_root itf_paths) ^ "\n")
  in
  Printf.printf "DIGEST stated=%s derived=%s\n%!" corpus_digest derived;
  let check label expected actual =
    if expected <> actual then
      fail
        (Printf.sprintf "counts: %s expected %d got %d" label expected actual)
  in
  check "total" expected_total total;
  check "bound accepted" expected_bound_accepted bound_accepted;
  check "bound refusal" expected_bound_refusal bound_refusal;
  check "excluded refusal" expected_excluded_refusal excluded_refusal;
  check "accepted outside" expected_accepted_outside accepted_outside;
  check "reference refusals" expected_ref_refusal reference_refusals;
  check "reference accepts" expected_ref_accept
    (List.length expected_paths - reference_refusals);
  check "expected files" expected_files (List.length expected_paths);
  check "root expected" expected_root_expected root_expected;
  check "hand-verified" expected_hand hand;
  check "producer traces" expected_traces traces;
  let e0, e1, e2 = expected_exit_triple in
  check "exit 0" e0 (exit_count "0");
  check "exit 1" e1 (exit_count "1");
  check "exit 2" e2 (exit_count "2");
  if corpus_digest <> derived then
    fail (Printf.sprintf "digest: stated %s derived %s" corpus_digest derived);
  Printf.printf "WRITE-COUNTS ok=%d refused=%d mismatch=%d\n%!" !write_ok
    !write_refused !write_mismatch;
  match !failures with
  | 0 ->
      Printf.printf "CORPUS RESULT: pass\n%!";
      Printf.printf "CORPUS END-MARKER\n%!"
  | n ->
      Printf.printf "CORPUS RESULT: fail (%d mismatches)\n%!" n;
      exit 1
