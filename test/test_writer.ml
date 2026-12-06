(* Acceptance cells for the writer. Each cell prints its own result line; a
   run with no cell output is a failed runner. Licence: AGPL-3.0-or-later;
   see README.md. *)

module Reader = Itf.Reader
module Value = Itf.Value
module Writer = Itf.Writer

let failures = ref 0

let cell name f =
  match
    try Ok (f ()) with
    | Failure message -> Error message
    | exn -> Error (Printexc.to_string exn)
  with
  | Ok detail ->
      if detail = "" then Printf.printf "PASS %s\n%!" name
      else Printf.printf "PASS %s: %s\n%!" name detail
  | Error message ->
      incr failures;
      Printf.printf "FAIL %s: %s\n%!" name message

let require label condition = if not condition then failwith label

let require_int label expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %d, got %d" label expected actual)

let require_string label expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S, got %S" label expected actual)

let require_kind label expected (error : Value.error) =
  if expected <> error.Value.kind then
    failwith
      (Printf.sprintf "%s: expected %s, got %s" label (Value.kind_name expected)
         (Value.kind_name error.Value.kind))

let ok label (result : (string, Value.error) result) =
  match result with
  | Ok text -> text
  | Error error ->
      failwith
        (Printf.sprintf "%s: unexpected refusal: %s (%S)" label
           (Value.kind_name error.kind)
           error.text)

let refused label (result : (string, Value.error) result) =
  match result with
  | Error error -> error
  | Ok text ->
      failwith (Printf.sprintf "%s: expected a refusal, got %S" label text)

let bigint text =
  match Value.bigint_of_text text with
  | Ok value -> value
  | Error error -> failwith ("fixture bigint: " ^ Value.kind_name error.kind)

let string text =
  match Value.string text with
  | Ok value -> value
  | Error error -> failwith ("fixture string: " ^ Value.kind_name error.kind)

let record fields =
  match Value.record fields with
  | Ok value -> value
  | Error error -> failwith ("fixture record: " ^ Value.kind_name error.kind)

let map entries =
  match Value.map entries with
  | Ok value -> value
  | Error error -> failwith ("fixture map: " ^ Value.kind_name error.kind)

let rendered value = ok "render" (Writer.write_value value)

let require_render label expected value =
  require_string label expected (rendered value)

let digest text = Digest.to_hex (Digest.string text)
let is_dir path = Sys.file_exists path && Sys.is_directory path

(* [dune runtest] runs the executable beside a copied fixtures directory;
   [dune exec] and run_tests.sh run it from the project root. *)
let fixture_dir () =
  match Sys.getenv_opt "ITF_FIXTURES" with
  | Some path when is_dir path -> path
  | _ -> (
      let candidates = [ "test/fixtures"; "fixtures" ] in
      match List.find_opt is_dir candidates with
      | Some path -> path
      | None -> failwith "fixtures directory not found")

let read_file path = In_channel.with_open_bin path In_channel.input_all

let read_trace name bytes =
  match Reader.read bytes with
  | Reader.Completed trace -> trace
  | Reader.Refused refusal ->
      failwith
        (Printf.sprintf "%s: read refused: %s" name
           (Reader.kind_name refusal.kind))
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "%s: unexpected stop at node %d" name visit.Reader.count)

let write_trace name trace =
  match Writer.write_trace trace with
  | Ok text -> text
  | Error error ->
      failwith
        (Printf.sprintf "%s: write refused: %s" name
           (Value.kind_name error.kind))

let first_state_value trace =
  match trace.Reader.states with
  | [ { Reader.values = [ (_, value) ]; _ } ] -> value
  | _ -> failwith "expected one state with one value"

(* One cell per ADR-015 form, exact bytes. *)

let bool_form () =
  require_render "true" "true" (Value.bool true);
  require_render "false" "false" (Value.bool false);
  "true and false"

let string_form () =
  require_render "plain" "\"text\"" (string "text");
  "\"text\""

let bigint_form () =
  require_render "zero" "{\"#bigint\":\"0\"}" (bigint "0");
  require_render "negative" "{\"#bigint\":\"-12\"}" (bigint "-12");
  "canonical decimal text inside #bigint"

let list_form () =
  require_render "list" "[true,{\"#bigint\":\"1\"}]"
    (Value.list [ Value.bool true; bigint "1" ]);
  "[true,{\"#bigint\":\"1\"}]"

let tuple_form () =
  require_render "tuple" "{\"#tup\":[\"a\"]}" (Value.tuple [ string "a" ]);
  "{\"#tup\":[\"a\"]}"

let set_form () =
  require_render "set" "{\"#set\":[{\"#bigint\":\"1\"},{\"#bigint\":\"2\"}]}"
    (Value.set [ bigint "2"; bigint "1" ]);
  "{\"#set\":[...]} with rendered-form order"

let map_form () =
  require_render "map" "{\"#map\":[[{\"#bigint\":\"1\"},true]]}"
    (map [ [ bigint "1"; Value.bool true ] ]);
  "{\"#map\":[[k,v]]}"

let record_form () =
  require_render "record" "{\"b\":true,\"a\":{\"#bigint\":\"1\"}}"
    (record [ ("b", Value.bool true); ("a", bigint "1") ]);
  "field order is the insertion order"

let variant_form () =
  require_render "variant" "{\"tag\":\"Some\",\"value\":{\"#tup\":[]}}"
    (Value.variant "Some" (Value.tuple []));
  "tag before value"

let unit_form () =
  require_render "unit" "{\"tag\":\"UNIT\"}" Value.unit;
  "{\"tag\":\"UNIT\"}"

let unserializable_form () =
  require_render "unserializable" "{\"#unserializable\":\"x\"}"
    (Value.unserializable "x");
  "{\"#unserializable\":\"x\"}"

(* Escaping. *)

let escaping () =
  require_render "quote" "\"a\\\"b\"" (string "a\"b");
  require_render "backslash" "\"a\\\\b\"" (string "a\\b");
  require_render "short escapes" "\"\\b\\f\\n\\r\\t\""
    (string "\x08\x0c\x0a\x0d\x09");
  require_render "nul and unit separator" "\"\\u0000\\u001f\""
    (string "\x00\x1f");
  require_render "del raw" "\"\x7f\"" (string "\x7f");
  require_render "non-ascii raw" "\"\xe2\x97\x86\"" (string "\xe2\x97\x86");
  require_render "printable raw" "\"<> &/\"" (string "<> &/");
  "required escapes only; DEL, printable ASCII and UTF-8 pass raw"

let escaping_minimal () =
  for code = 0 to 0x1f do
    let expected =
      match code with
      | 0x08 -> "\\b"
      | 0x09 -> "\\t"
      | 0x0a -> "\\n"
      | 0x0c -> "\\f"
      | 0x0d -> "\\r"
      | code -> Printf.sprintf "\\u%04x" code
    in
    require_string
      (Printf.sprintf "control %02x" code)
      ("\"" ^ expected ^ "\"")
      (rendered (string (String.make 1 (Char.chr code))))
  done;
  require_string "quote" "\"\\\"\"" (rendered (string "\""));
  require_string "backslash" "\"\\\\\"" (rendered (string "\\"));
  require_string "solidus" "\"/\"" (rendered (string "/"));
  "only the characters JSON requires are escaped, with short escapes first"

(* Determinism. *)

let determinism_set () =
  let forward = Value.set [ string "a"; string "b"; string "c" ] in
  let backward = Value.set [ string "c"; string "b"; string "a" ] in
  let first = rendered forward in
  require_string "construction order" first (rendered backward);
  require_string "digest" (digest first) (digest (rendered backward));
  let repeats = List.init 64 (fun _ -> rendered forward) in
  require "repeated writes" (List.for_all (fun text -> text = first) repeats);
  "construction order does not affect bytes or digest"

let determinism_map () =
  let entry key value = [ bigint key; string value ] in
  let first = map [ entry "1" "a"; entry "2" "b" ] in
  let second = map [ entry "2" "b"; entry "1" "a" ] in
  let text = rendered first in
  require_string "construction order" text (rendered second);
  require_string "digest" (digest text) (digest (rendered second));
  let repeats = List.init 64 (fun _ -> rendered first) in
  require "repeated writes" (List.for_all (fun item -> item = text) repeats);
  "map construction order does not affect bytes or digest"

let determinism_record () =
  let left = record [ ("b", Value.bool true); ("a", Value.unit) ] in
  let right = record [ ("a", Value.unit); ("b", Value.bool true) ] in
  require_render "left" "{\"b\":true,\"a\":{\"tag\":\"UNIT\"}}" left;
  require_render "right" "{\"a\":{\"tag\":\"UNIT\"},\"b\":true}" right;
  require "different order, different bytes" (rendered left <> rendered right);
  "fields emit in insertion order and are never sorted"

let determinism_trace () =
  let path = Filename.concat (fixture_dir ()) "roundtrip-nested.json" in
  let trace = read_trace "nested" (read_file path) in
  let first = write_trace "nested" trace in
  let repeats = List.init 64 (fun _ -> write_trace "nested" trace) in
  require "repeated trace writes"
    (List.for_all (fun text -> text = first) repeats);
  require_string "trace digest" (digest first)
    (digest (write_trace "nested" trace));
  "64 writes over one trace produce one digest"

(* Object member order. The trace value, each state value and the extras
   report sort their members by rendered form; two member orders of one
   logical trace produce identical bytes. *)

let object_member_order () =
  let first =
    {|{"vars":["x"],"states":[{"x":true,"#meta":{"index":0}}],"extra":1,"#meta":{"z":2},"loop":3,"params":[]}|}
  in
  let second =
    {|{"params":[],"loop":3,"#meta":{"z":2},"extra":1,"states":[{"#meta":{"index":0},"x":true}],"vars":["x"]}|}
  in
  let expected =
    {|{"#meta":{"z":2},"extra":1,"loop":3,"params":[],"states":[{"#meta":{"index":0},"x":true}],"vars":["x"]}|}
  in
  let bytes input = write_trace input (read_trace input input) in
  require_string "sorted member order" expected (bytes first);
  require_string "input order does not affect bytes" (bytes first)
    (bytes second);
  require_string "digest" (digest (bytes first)) (digest (bytes second));
  "trace, state and extras members sort; two input orders agree"

(* Sort rules. *)

let set_sort_rule () =
  let value = Value.set [ string "a"; string "a!" ] in
  require_render "prefix and quote" "{\"#set\":[\"a!\",\"a\"]}" value;
  "rendered byte order, not content order"

let map_sort_rule () =
  let keys =
    map [ [ bigint "2"; Value.bool true ]; [ bigint "10"; string "x" ] ]
  in
  require_render "key order"
    "{\"#map\":[[{\"#bigint\":\"10\"},\"x\"],[{\"#bigint\":\"2\"},true]]}" keys;
  let same_key =
    map [ [ bigint "1"; string "z" ]; [ bigint "1"; string "a" ] ]
  in
  require_render "value order"
    "{\"#map\":[[{\"#bigint\":\"1\"},\"a\"],[{\"#bigint\":\"1\"},\"z\"]]}"
    same_key;
  "rendered key, then rendered value"

(* Write-direction refusals. *)

let non_canonical_refusals () =
  List.iter
    (fun text ->
      let error =
        refused ("write " ^ text) (Writer.write_value (bigint text))
      in
      require_kind ("kind for " ^ text) Value.Non_canonical_integer_text error;
      require_string ("text for " ^ text) text error.text;
      require "write refusal carries no offset" (error.offset = None))
    [ "007"; "00"; "-0" ];
  "007, 00 and -0 construct and are refused on write"

let shape_chunk_reads_but_does_not_write () =
  let input =
    {|{"vars":["x"],"states":[{"x":{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":[{"#bigint":"01"}]}}]}|}
  in
  let trace = read_trace "chunk" input in
  let error =
    refused "chunk write" (Writer.write_value (first_state_value trace))
  in
  require_kind "chunk kind" Value.Non_canonical_integer_text error;
  require_string "chunk text" "01" error.text;
  let error = refused "trace write" (Writer.write_trace trace) in
  require_kind "trace kind" Value.Non_canonical_integer_text error;
  "accepted chunk text is preserved on read and refused on write"

let shape_member_order () =
  let input =
    {|{"vars":["x"],"states":[{"x":{"c":[{"#bigint":"1"}],"s":{"#bigint":"1"},"e":{"#bigint":"0"}}}]}|}
  in
  let trace = read_trace "shape order" input in
  require_render "shape order"
    "{\"s\":{\"#bigint\":\"1\"},\"e\":{\"#bigint\":\"0\"},\"c\":[{\"#bigint\":\"1\"}]}"
    (first_state_value trace);
  "s, e, c emit in shape order whatever the input order"

(* Empty forms and round-trip closure. *)

let empty_forms () =
  require_render "empty list" "[]" (Value.list []);
  require_render "empty tuple" "{\"#tup\":[]}" (Value.tuple []);
  require_render "empty set" "{\"#set\":[]}" (Value.set []);
  require_render "empty map" "{\"#map\":[]}" (map []);
  require_render "empty record" "{}" (record []);
  let empty_trace =
    match Reader.make_trace ~vars:[] ~states:[] () with
    | Ok trace -> trace
    | Error refusal -> failwith ("empty trace: " ^ Reader.kind_name refusal.kind)
  in
  require_string "empty trace" "{\"states\":[],\"vars\":[]}"
    (ok "trace" (Writer.write_trace empty_trace));
  let no_states =
    match Reader.make_trace ~vars:[ "x" ] ~states:[] () with
    | Ok trace -> trace
    | Error refusal ->
        failwith ("empty states: " ^ Reader.kind_name refusal.kind)
  in
  require_string "empty states" "{\"states\":[],\"vars\":[\"x\"]}"
    (ok "states" (Writer.write_trace no_states));
  "empty containers, empty vars array and empty states array"

let round_trip_fixtures () =
  let dir = fixture_dir () in
  let names = Sys.readdir dir |> Array.to_list |> List.sort String.compare in
  let count = ref 0 in
  List.iter
    (fun name ->
      if Filename.check_suffix name ".json" then begin
        incr count;
        let bytes = read_file (Filename.concat dir name) in
        let trace = read_trace name bytes in
        require_string ("bytes for " ^ name) bytes (write_trace name trace)
      end)
    names;
  require "fixtures present" (!count > 0);
  require_int "fixture count" 21 !count;
  "every fixture reads and writes back byte-identical"

let () =
  cell "form: bool" bool_form;
  cell "form: string" string_form;
  cell "form: bigint" bigint_form;
  cell "form: list" list_form;
  cell "form: tuple" tuple_form;
  cell "form: set" set_form;
  cell "form: map" map_form;
  cell "form: record" record_form;
  cell "form: variant" variant_form;
  cell "form: unit" unit_form;
  cell "form: unserializable" unserializable_form;
  cell "escaping: quote, backslash, controls, DEL, UTF-8" escaping;
  cell "escaping: minimal set" escaping_minimal;
  cell "determinism: set" determinism_set;
  cell "determinism: map" determinism_map;
  cell "determinism: record order" determinism_record;
  cell "determinism: trace" determinism_trace;
  cell "order: object members sort by rendered form" object_member_order;
  cell "sort: set rendered form" set_sort_rule;
  cell "sort: map rendered key then value" map_sort_rule;
  cell "refusal: non-canonical integer text" non_canonical_refusals;
  cell "refusal: chunk text reads but does not write"
    shape_chunk_reads_but_does_not_write;
  cell "shape: s, e, c order" shape_member_order;
  cell "edge: empty forms and empty trace" empty_forms;
  cell "round-trip: fixture corpus" round_trip_fixtures;
  if !failures = 0 then Printf.printf "CELLS: 25 passed\n%!"
  else (
    Printf.printf "CELLS: %d failed\n%!" !failures;
    exit 1)
