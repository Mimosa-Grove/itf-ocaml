(* Acceptance cells for the value type. Each cell prints its own result line;
   a run with no cell output is a failed runner. Licence: AGPL-3.0-or-later;
   see README.md. *)

module Value = Itf.Value
module Json = Itf.Json
module Reader = Itf.Reader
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

let require condition message = if not condition then failwith message

let require_int label expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %d, got %d" label expected actual)

let require_string label expected actual =
  if expected <> actual then
    failwith (Printf.sprintf "%s: expected %S, got %S" label expected actual)

let ok label (value : (Value.t, Value.error) result) =
  match value with
  | Ok value -> value
  | Error error ->
      failwith (Printf.sprintf "%s: unexpected refusal: %s" label error.text)

let refused label (result : (Value.t, Value.error) result) =
  match result with
  | Error error -> error
  | Ok _ -> failwith (label ^ ": expected a refusal")

let require_kind label (expected : Value.error_kind) actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "%s: expected %s, got %s" label (Value.kind_name expected)
         (Value.kind_name actual))

let form_name (value : Value.t) =
  match value with
  | Bool _ -> "bool"
  | String _ -> "string"
  | Bigint _ -> "bigint"
  | List _ -> "list"
  | Tuple _ -> "tuple"
  | Set _ -> "set"
  | Map _ -> "map"
  | Record _ -> "record"
  | Variant _ -> "variant"
  | Unit -> "unit"
  | Unserializable _ -> "unserializable"

let constructors_accept_every_form () =
  let values =
    [
      Value.bool true;
      ok "string" (Value.string "\xe2\x97\x86 text");
      ok "bigint" (Value.bigint_of_text "-12");
      Value.list [ Value.unit; Value.bool false ];
      Value.tuple [ Value.bigint_of_text "0" |> ok "bigint 0" ];
      Value.set [ Value.unit ];
      ok "map" (Value.map [ [ Value.unit; Value.bool true ] ]);
      ok "record" (Value.record [ ("a", Value.unit) ]);
      Value.variant "SomeTag" Value.unit;
      Value.unit;
      Value.unserializable "x";
    ]
  in
  require_int "forms" 11 (List.length values);
  require_string "form names"
    "bool,string,bigint,list,tuple,set,map,record,variant,unit,unserializable"
    (String.concat "," (List.map form_name values));
  "eleven forms, each through its constructor"

let bigint_grammar_refusals () =
  let check text =
    let error = refused ("bigint " ^ text) (Value.bigint_of_text text) in
    require_kind ("kind for " ^ text) Value.Non_decimal_integer_text error.kind;
    require_string ("carried text for " ^ text) text error.text
  in
  List.iter check
    [ ""; "+1"; "12a"; "1.5"; "-"; " 1"; "--1"; "1 "; "true"; "null" ];
  require_string "kind name" "non-decimal integer text"
    (Value.kind_name Value.Non_decimal_integer_text);
  "empty, +1, 12a, 1.5, minus alone, spaces, double sign and rendered \
   non-string forms refused"

let bigint_grammar_acceptance () =
  let long = "9" ^ String.make 99 '1' in
  let check text =
    match Value.bigint_of_text text with
    | Ok (Bigint kept) -> require_string ("round-trip " ^ text) text kept
    | Ok _ -> failwith (text ^ ": constructed a non-bigint form")
    | Error error ->
        failwith
          (Printf.sprintf "%s: refused as %s" text (Value.kind_name error.kind))
  in
  List.iter check [ "0"; "-0"; "007"; "00"; "-12345678901234567890"; long ];
  require_int "long length" 100 (String.length long);
  "grammar-legal text constructs and round-trips byte-identical, including 100 \
   digits"

let bigint_canonicality_is_a_write_side_rule () =
  let canonical text expected =
    require
      (Value.is_canonical_text text = expected)
      (Printf.sprintf "%S canonicality" text)
  in
  canonical "0" true;
  canonical "-12" true;
  canonical "007" false;
  canonical "00" false;
  canonical "-0" false;
  canonical "12a" false;
  canonical "+1" false;
  let value = ok "non-canonical" (Value.bigint_of_text "007") in
  require
    (match value with Bigint "007" -> true | _ -> false)
    "non-canonical text is kept verbatim";
  "007 and -0 construct (grammar only); canonical text is a write-side check"

let map_refusals () =
  let check entries arity =
    let error = refused ("map arity " ^ arity) (Value.map entries) in
    require_kind ("kind for arity " ^ arity) Value.Map_entry_not_pair error.kind;
    require_string ("carried arity " ^ arity) arity error.text
  in
  check [ [] ] "0";
  check [ [ Value.unit ] ] "1";
  check [ [ Value.unit; Value.unit; Value.unit ] ] "3";
  check [ [ Value.unit; Value.unit ]; [ Value.unit ] ] "1";
  let value =
    ok "map"
      (Value.map [ [ Value.bigint_of_text "0" |> ok "key"; Value.unit ] ])
  in
  require
    (match value with Map [ (Bigint "0", Unit) ] -> true | _ -> false)
    "pair order preserved";
  require_string "kind name" "map entry is not a pair"
    (Value.kind_name Value.Map_entry_not_pair);
  "entries of arity 0, 1 and 3 refused; arity 2 accepted with order kept"

let record_duplicates_and_order () =
  let error =
    refused "duplicate"
      (Value.record [ ("a", Value.unit); ("a", Value.bool true) ])
  in
  require_kind "duplicate kind" Value.Duplicate_record_field error.kind;
  require_string "duplicate field" "a" error.text;
  require_string "kind name" "duplicate record field"
    (Value.kind_name Value.Duplicate_record_field);
  let value =
    ok "record"
      (Value.record
         [ ("b", Value.unit); ("a", Value.bool true); ("c", Value.unit) ])
  in
  match value with
  | Record fields ->
      require_string "field order" "b,a,c"
        (String.concat "," (List.map fst fields));
      "duplicate refused, insertion order preserved"
  | _ -> failwith "constructed a non-record form"

let record_read_validation () =
  let string text = ok text (Value.string text) in
  let s = ok "s" (Value.bigint_of_text "1") in
  let e = ok "e" (Value.bigint_of_text "0") in
  let cases =
    [
      ("tag UNIT", [ ("tag", string "UNIT") ]);
      ("tag/value", [ ("tag", string "x"); ("value", Value.bool true) ]);
      ("misordered shape", [ ("c", Value.list []); ("s", s); ("e", e) ]);
    ]
  in
  List.iter
    (fun (label, fields) ->
      let error = refused label (Value.record_read fields) in
      require_kind (label ^ " kind") Value.Ambiguous_record_shape error.kind;
      require_string (label ^ " name") "ambiguous record shape"
        (Value.kind_name error.kind))
    cases;
  let error =
    refused "duplicate"
      (Value.record_read [ ("a", Value.unit); ("a", Value.bool true) ])
  in
  require_kind "duplicate kind" Value.Duplicate_record_field error.kind;
  let error = refused "hash field" (Value.record_read [ ("#x", Value.unit) ]) in
  require_kind "hash field kind" Value.Record_hash_field error.kind;
  let wide prefix count =
    List.init count (fun index -> (prefix ^ string_of_int index, Value.unit))
  in
  let wide_duplicate =
    wide "f" 9 @ [ ("f3", Value.bool true); ("f1", Value.bool true) ]
  in
  let error = refused "wide duplicate" (Value.record_read wide_duplicate) in
  require_kind "wide duplicate kind" Value.Duplicate_record_field error.kind;
  require_string "wide duplicate field" "f3" error.text;
  let wide_hash = wide "f" 9 @ [ ("#x", Value.unit) ] in
  let error = refused "wide hash field" (Value.record_read wide_hash) in
  require_kind "wide hash field kind" Value.Record_hash_field error.kind;
  let error = refused "wide hash field name" (Value.record_read wide_hash) in
  require_string "wide hash field text" "#x" error.text;
  ok "wide record" (Value.record_read (wide "g" 12)) |> ignore;
  let accepted =
    [
      ("plain", [ ("b", Value.unit); ("a", Value.bool true) ]);
      ( "non-string tag",
        [ ("tag", Value.bool true); ("value", Value.bool false) ] );
      ("tag alone", [ ("tag", string "x") ]);
      ("tag alone non-string", [ ("tag", Value.bool true) ]);
      ("shape order", [ ("s", s); ("e", e); ("c", Value.list []) ]);
    ]
  in
  List.iter
    (fun (label, fields) ->
      let value = ok label (Value.record_read fields) in
      match value with
      | Record read ->
          require_string (label ^ " fields")
            (String.concat "," (List.map fst fields))
            (String.concat "," (List.map fst read));
          let bytes =
            match Writer.write_value value with
            | Ok bytes -> bytes
            | Error error ->
                failwith (label ^ " write: " ^ Value.kind_name error.kind)
          in
          let decoded =
            match Json.parse bytes with
            | Json.Refused error ->
                failwith
                  (Printf.sprintf "%s: writer bytes are not JSON at byte %d"
                     label error.offset)
            | Json.Stopped visit ->
                failwith
                  (Printf.sprintf "%s: writer bytes parse stopped at %d" label
                     visit.Json.count)
            | Json.Completed tree -> (
                match Reader.decode_value tree with
                | Reader.Completed decoded -> decoded
                | Reader.Refused refusal ->
                    failwith
                      (label ^ " decode: " ^ Reader.kind_name refusal.kind)
                | Reader.Stopped visit ->
                    failwith
                      (Printf.sprintf "%s: decode stopped at %d" label
                         visit.Reader.count))
          in
          require (Value.equal value decoded) (label ^ " round-trip identity")
      | _ -> failwith (label ^ " built a non-record form"))
    accepted;
  "record_read refuses the same field sets as record and keeps field order"

let record_shape_collisions () =
  let error_of label fields =
    let error = refused label (Value.record fields) in
    require_string (label ^ " kind") "ambiguous record shape"
      (Value.kind_name error.kind);
    error.text
  in
  let text =
    error_of "tag/value"
      [ ("tag", ok "tag" (Value.string "x")); ("value", Value.bool true) ]
  in
  require_string "tag/value fields" "tag,value" text;
  let text = error_of "tag UNIT" [ ("tag", ok "tag" (Value.string "UNIT")) ] in
  require_string "tag UNIT fields" "tag" text;
  let text =
    error_of "misordered shape"
      [
        ("c", Value.list []);
        ("s", ok "s" (Value.bigint_of_text "1"));
        ("e", ok "e" (Value.bigint_of_text "0"));
      ]
  in
  require_string "misordered fields" "c,s,e" text;
  "tag/value, the tag UNIT set and a misordered s,e,c refused at construction"

let record_shape_preserved () =
  let s = ok "s" (Value.bigint_of_text "1") in
  let e = ok "e" (Value.bigint_of_text "0") in
  let c = Value.list [ ok "chunk" (Value.bigint_of_text "0") ] in
  let value = ok "shape" (Value.record [ ("s", s); ("e", e); ("c", c) ]) in
  let bytes =
    match Writer.write_value value with
    | Ok bytes -> bytes
    | Error error -> failwith ("shape write: " ^ Value.kind_name error.kind)
  in
  require_string "canonical bytes"
    {|{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":[{"#bigint":"0"}]}|} bytes;
  let decoded =
    match Json.parse bytes with
    | Json.Refused error ->
        failwith (Printf.sprintf "parse refused at byte %d" error.offset)
    | Json.Stopped visit ->
        failwith (Printf.sprintf "parse stopped at %d" visit.Json.count)
    | Json.Completed tree -> (
        match Reader.decode_value tree with
        | Reader.Completed decoded -> decoded
        | Reader.Refused refusal ->
            failwith ("decode refused: " ^ Reader.kind_name refusal.kind)
        | Reader.Stopped visit ->
            failwith (Printf.sprintf "decode stopped at %d" visit.Reader.count))
  in
  require (Value.equal value decoded) "round-trip identity";
  "the in-shape-order s,e,c record constructs, writes and reads back identical"

let record_round_trip_identity () =
  let bigint text = ok text (Value.bigint_of_text text) in
  let records =
    [
      [ ("a", Value.unit); ("b", Value.bool true) ];
      [ ("tag", Value.bool true); ("value", Value.bool false) ];
      [ ("value", Value.unit); ("tag", Value.bool true) ];
      [ ("s", bigint "1"); ("e", bigint "0"); ("c", Value.list [ bigint "0" ]) ];
      [
        ("s", bigint "1");
        ("e", bigint "0");
        ("c", Value.list []);
        ("d", Value.bool true);
      ];
      [ ("tag", Value.bool true) ];
      [ ("tag", ok "tag" (Value.string "x")) ];
    ]
  in
  List.iter
    (fun fields ->
      let label = String.concat "," (List.map fst fields) in
      let value = ok ("record " ^ label) (Value.record fields) in
      let bytes =
        match Writer.write_value value with
        | Ok bytes -> bytes
        | Error error ->
            failwith ("write " ^ label ^ ": " ^ Value.kind_name error.kind)
      in
      let decoded =
        match Json.parse bytes with
        | Json.Refused error ->
            failwith (Printf.sprintf "parse refused at byte %d" error.offset)
        | Json.Stopped visit ->
            failwith (Printf.sprintf "parse stopped at %d" visit.Json.count)
        | Json.Completed tree -> (
            match Reader.decode_value tree with
            | Reader.Completed decoded -> decoded
            | Reader.Refused refusal ->
                failwith
                  ("decode " ^ label ^ ": " ^ Reader.kind_name refusal.kind)
            | Reader.Stopped visit ->
                failwith
                  (Printf.sprintf "decode %s stopped at %d" label
                     visit.Reader.count))
      in
      require (Value.equal value decoded) ("round trip " ^ label))
    records;
  "every constructible record that writes reads back as the same value"

let string_utf8 () =
  let error = refused "invalid utf8" (Value.string "a\xffb") in
  require_kind "utf8 kind" Value.Invalid_utf8 error.kind;
  require_string "utf8 text" "a\xffb" error.text;
  require
    (match error.offset with Some 1 -> true | _ -> false)
    "offset names the invalid byte";
  let error = refused "lone continuation" (Value.string "\x80") in
  require
    (match error.offset with Some 0 -> true | _ -> false)
    "lone continuation offset";
  let error = refused "overlong" (Value.string "\xc0\xaf") in
  require_kind "overlong kind" Value.Invalid_utf8 error.kind;
  require
    (match Value.string "\xe2\x97\x86" with
    | Ok (String "\xe2\x97\x86") -> true
    | _ -> false)
    "diamond accepted";
  require_string "kind name" "invalid UTF-8"
    (Value.kind_name Value.Invalid_utf8);
  "invalid bytes refused with offsets; multi-byte text accepted"

let equality_records_order_sensitive () =
  let first =
    ok "first" (Value.record [ ("a", Value.unit); ("b", Value.bool true) ])
  in
  let same =
    ok "same" (Value.record [ ("a", Value.unit); ("b", Value.bool true) ])
  in
  let swapped =
    ok "swapped" (Value.record [ ("b", Value.bool true); ("a", Value.unit) ])
  in
  require (Value.equal first same) "equal records";
  require (not (Value.equal first swapped)) "record order is significant";
  "records compare by field order"

let equality_sets_and_maps_order_insensitive () =
  let set_a =
    Value.set
      [ Value.unit; Value.bool true; Value.bigint_of_text "1" |> ok "1" ]
  in
  let set_b =
    Value.set
      [ Value.bigint_of_text "1" |> ok "1"; Value.unit; Value.bool true ]
  in
  require (Value.equal set_a set_b) "set values are unordered";
  let key = ok "key" (Value.bigint_of_text "0") in
  let map_a =
    ok "map a"
      (Value.map [ [ key; Value.unit ]; [ Value.bool true; Value.bool false ] ])
  in
  let map_b =
    ok "map b"
      (Value.map [ [ Value.bool true; Value.bool false ]; [ key; Value.unit ] ])
  in
  let map_c =
    ok "map c"
      (Value.map [ [ key; Value.unit ]; [ Value.bool true; Value.unit ] ])
  in
  require (Value.equal map_a map_b) "map values are unordered";
  require (not (Value.equal map_a map_c)) "map values compare by pair content";
  require
    (not (Value.equal set_a (Value.set [ Value.unit; Value.bool true ])))
    "set length is part of the value";
  require
    (not
       (Value.equal
          (Value.set [ Value.unit; Value.unit ])
          (Value.set [ Value.unit; Value.bool true ])))
    "repeated set elements count once per occurrence";
  "set and map values ignore construction order, not content"

let equality_variant_payload () =
  let base = Value.variant "Tag" Value.unit in
  require
    (Value.equal base (Value.variant "Tag" Value.unit))
    "same tag and payload";
  require
    (not (Value.equal base (Value.variant "Tag" (Value.bool true))))
    "payload identity";
  require
    (not (Value.equal base (Value.variant "Other" Value.unit)))
    "tag identity";
  require
    (not
       (Value.equal base
          (ok "record"
             (Value.record [ ("tag", Value.unit); ("value", Value.bool true) ]))))
    "a variant is not a record";
  "variant equality is tag plus payload identity"

let equality_unit_and_unserializable () =
  require (Value.equal Value.unit Value.unit) "unit is itself";
  let a = Value.unserializable "x" in
  require (Value.equal a (Value.unserializable "x")) "same text";
  require (not (Value.equal a (Value.unserializable "y"))) "different text";
  require
    (not (Value.equal a (ok "string" (Value.string "x"))))
    "unserializable is not a string";
  require (not (Value.equal Value.unit a)) "unit is not unserializable";
  "unit and unserializable compare by form and text"

let no_null_form () =
  (* [form_name] matches every constructor with no wildcard arm. Adding a
     twelfth constructor leaves that match incomplete, which the dev profile
     treats as an error, so the type cannot gain a null form silently. *)
  let names =
    List.map form_name
      [
        Value.bool false;
        ok "string" (Value.string "");
        ok "bigint" (Value.bigint_of_text "0");
        Value.list [];
        Value.tuple [];
        Value.set [];
        ok "map" (Value.map []);
        ok "record" (Value.record []);
        Value.variant "Tag" Value.unit;
        Value.unit;
        Value.unserializable "";
      ]
  in
  require_int "forms" 11 (List.length names);
  require (not (List.mem "null" names)) "no null form exists";
  require (not (List.mem "number" names)) "no bare number form exists";
  "eleven forms, no null and no bare number"

let () =
  cell "constructors: acceptance for every form" constructors_accept_every_form;
  cell "bigint: grammar refusals" bigint_grammar_refusals;
  cell "bigint: grammar acceptance and round-trip" bigint_grammar_acceptance;
  cell "bigint: canonicality is a write-side rule"
    bigint_canonicality_is_a_write_side_rule;
  cell "map: non-pair entry refused" map_refusals;
  cell "record: duplicate field refused, order kept" record_duplicates_and_order;
  cell "record: colliding field sets refused" record_shape_collisions;
  cell "record: record_read validates the same law" record_read_validation;
  cell "record: in-shape-order s,e,c preserved" record_shape_preserved;
  cell "record: constructible records round-trip" record_round_trip_identity;
  cell "string: non-UTF-8 refused" string_utf8;
  cell "equality: record order sensitivity" equality_records_order_sensitive;
  cell "equality: set and map value insensitivity"
    equality_sets_and_maps_order_insensitive;
  cell "equality: variant payload identity" equality_variant_payload;
  cell "equality: unit and unserializable identity"
    equality_unit_and_unserializable;
  cell "no null: the form universe" no_null_form;
  if !failures = 0 then Printf.printf "CELLS: 16 passed\n%!"
  else (
    Printf.printf "CELLS: %d failed\n%!" !failures;
    exit 1)
