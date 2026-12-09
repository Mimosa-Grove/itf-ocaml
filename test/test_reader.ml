(* Acceptance cells for the reader. Each cell prints its own result line; a
   run with no cell output is a failed runner. Licence: AGPL-3.0-or-later;
   see README.md. *)

module Reader = Itf.Reader
module Value = Itf.Value
module Writer = Itf.Writer
module Json_ast = Itf.Json_ast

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

let require_opt_int label expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "%s: expected %s, got %s" label
         (match expected with Some n -> string_of_int n | None -> "none")
         (match actual with Some n -> string_of_int n | None -> "none"))

let require_string_list label expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "%s: expected [%s], got [%s]" label
         (String.concat ";" expected)
         (String.concat ";" actual))

let parse_ok input =
  match Itf.Json.parse input with
  | Itf.Json.Completed tree -> tree
  | Itf.Json.Refused error ->
      failwith
        (Printf.sprintf "parse: unexpected refusal at byte %d" error.offset)
  | Itf.Json.Stopped visit ->
      failwith (Printf.sprintf "parse: unexpected stop at node %d" visit.count)

let describe (refusal : Reader.refusal) =
  Printf.sprintf "%s at %s"
    (Reader.kind_name refusal.kind)
    (match refusal.path with Some path -> path | None -> "-")

let require_path label expected (refusal : Reader.refusal) =
  match refusal.Reader.path with
  | Some path when path = expected -> ()
  | Some path ->
      failwith
        (Printf.sprintf "%s: expected path %S, got %S" label expected path)
  | None -> failwith (label ^ ": expected a path")

let require_class label expected refusal =
  match (expected, Reader.class_number refusal.Reader.kind) with
  | None, None -> ()
  | Some want, Some got when want = got -> ()
  | _ ->
      failwith
        (Printf.sprintf "%s: class mismatch on %s" label
           (Reader.kind_name refusal.kind))

let require_text label expected refusal =
  if refusal.Reader.text <> Some expected then
    failwith (Printf.sprintf "%s: expected text %S" label expected)

let read_ok input =
  match Reader.read input with
  | Reader.Completed trace -> trace
  | Reader.Refused refusal ->
      failwith ("unexpected refusal: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "unexpected stop at node %d (%s)" visit.Reader.count
           visit.Reader.path)

let read_refused label input =
  match Reader.read input with
  | Reader.Refused refusal -> refusal
  | Reader.Completed _ -> failwith (label ^ ": expected a refusal")
  | Reader.Stopped _ -> failwith (label ^ ": expected a refusal, got a stop")

let decode_ok label input =
  match Reader.decode_value (parse_ok input) with
  | Reader.Completed value -> value
  | Reader.Refused refusal ->
      failwith (label ^ ": unexpected refusal: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "%s: unexpected stop at node %d" label
           visit.Reader.count)

let decode_refused label input =
  match Reader.decode_value (parse_ok input) with
  | Reader.Refused refusal -> refusal
  | Reader.Completed _ -> failwith (label ^ ": expected a refusal")
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "%s: expected a refusal, got a stop at node %d" label
           visit.Reader.count)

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

let require_form label expected value =
  require_string label expected (form_name value)

let bigint_text = function
  | Value.Bigint text -> text
  | value -> failwith ("expected a bigint, got " ^ form_name value)

let record_fields = function
  | Value.Record fields -> fields
  | value -> failwith ("expected a record, got " ^ form_name value)

let list_items = function
  | Value.List items -> items
  | value -> failwith ("expected a list, got " ^ form_name value)

let values_of_state (state : Reader.state) = List.map fst state.values

(* A trace carrying every accepted trace member and an unread extra. *)
let full_trace () =
  let input =
    {|{"vars":["x","y"],"states":[{"#meta":{"index":0},"x":{"#bigint":"1"},"y":{"#set":[]}},{"#meta":{"index":1},"x":{"#bigint":"2"},"y":{"#tup":[true]}}],"#meta":{"format":"ITF"},"loop":1,"params":[],"extra":42}|}
  in
  let trace = read_ok input in
  require_string_list "vars" [ "x"; "y" ] trace.Reader.vars;
  require_int "states" 2 (List.length trace.Reader.states);
  require_string_list "extra names" [ "extra" ] (Reader.extra_names trace);
  require_int "extras" 1 (List.length trace.Reader.extras);
  require_opt_int "loop" (Some 1) (Option.map int_of_string trace.Reader.loop);
  require "trace meta present" (Option.is_some trace.Reader.meta);
  (match trace.Reader.params with
  | Some [] -> ()
  | _ -> failwith "params: expected empty data");
  let first = List.nth trace.Reader.states 0 in
  let second = List.nth trace.Reader.states 1 in
  require_string_list "state keys" [ "x"; "y" ] (values_of_state first);
  require_string "first x" "1"
    (bigint_text (List.assoc "x" first.Reader.values));
  require_string "second x" "2"
    (bigint_text (List.assoc "x" second.Reader.values));
  require_string "first index" "0" (Option.get first.Reader.index);
  require_string "second index" "1" (Option.get second.Reader.index);
  "every member carried"

let trace_not_object () =
  let refusal = read_refused "array" "[]" in
  require "array kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "array path" "" refusal;
  require_class "array class" (Some 2) refusal;
  let refusal = read_refused "number" "42" in
  require "number kind" (refusal.Reader.kind = Reader.Trace_shape);
  "class 2 at the root"

let vars_cells () =
  let refusal = read_refused "missing" {|{"states":[]}|} in
  require "missing kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "missing path" "vars" refusal;
  require_class "missing class" (Some 2) refusal;
  let refusal = read_refused "not array" {|{"vars":{},"states":[]}|} in
  require "not array kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "not array path" "vars" refusal;
  let refusal = read_refused "element" {|{"vars":["x",1],"states":[]}|} in
  require "element kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "element path" "vars/1" refusal;
  require_class "element class" (Some 2) refusal;
  let refusal = read_refused "empty" {|{"vars":[],"states":[]}|} in
  require "empty kind" (refusal.Reader.kind = Reader.Vars_name);
  require_path "empty path" "vars" refusal;
  require_class "empty class" (Some 15) refusal;
  require_opt_int "empty offset" (Some 8) refusal.Reader.offset;
  let refusal = read_refused "empty name" {|{"vars":["x",""],"states":[]}|} in
  require "empty name kind" (refusal.Reader.kind = Reader.Vars_name);
  require_path "empty name path" "vars/1" refusal;
  require_class "empty name class" (Some 15) refusal;
  require_opt_int "empty name offset" (Some 13) refusal.Reader.offset;
  let trace = read_ok {|{"vars":["x"],"states":[]}|} in
  require_int "empty states accepted" 0 (List.length trace.Reader.states);
  "shape, name and class rules"

let states_cells () =
  let refusal = read_refused "missing" {|{"vars":["x"]}|} in
  require "missing kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "missing path" "states" refusal;
  let refusal = read_refused "not array" {|{"vars":["x"],"states":{}}|} in
  require_path "not array path" "states" refusal;
  let refusal = read_refused "state shape" {|{"vars":["x"],"states":[1]}|} in
  require "state kind" (refusal.Reader.kind = Reader.State_shape);
  require_path "state path" "states/0" refusal;
  require_class "state class" (Some 4) refusal;
  let trace = read_ok {|{"vars":["x"],"states":[{"x":true,"y":true}]}|} in
  let state = List.hd trace.Reader.states in
  require_string_list "every state key exposed" [ "x"; "y" ]
    (values_of_state state);
  "states array of objects"

let state_meta_cells () =
  let refusal =
    read_refused "not object"
      {|{"vars":["x"],"states":[{"#meta":true,"x":true}]}|}
  in
  require "meta kind" (refusal.Reader.kind = Reader.State_meta);
  require_path "meta path" "states/0/#meta" refusal;
  require_class "meta class" (Some 6) refusal;
  let refusal =
    read_refused "index string"
      {|{"vars":["x"],"states":[{"#meta":{"index":"0"},"x":true}]}|}
  in
  require "index kind" (refusal.Reader.kind = Reader.State_meta);
  require_path "index path" "states/0/#meta/index" refusal;
  require_class "index class" (Some 6) refusal;
  let refusal =
    read_refused "index float"
      {|{"vars":["x"],"states":[{"#meta":{"index":1.5},"x":true}]}|}
  in
  require "float kind" (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_path "float path" "states/0/#meta/index" refusal;
  require_class "float class" None refusal;
  let trace =
    read_ok {|{"vars":["x"],"states":[{"#meta":{"note":1},"x":true}]}|}
  in
  let state = List.hd trace.Reader.states in
  require "index absent" (state.Reader.index = None);
  "meta object and integer index"

let loop_cells () =
  let refusal =
    read_refused "float" {|{"vars":["x"],"states":[],"loop":1.5}|}
  in
  require "float kind" (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_path "float path" "loop" refusal;
  require_class "float class" None refusal;
  let refusal =
    read_refused "string" {|{"vars":["x"],"states":[],"loop":"1"}|}
  in
  require "string kind" (refusal.Reader.kind = Reader.Loop_shape);
  require_class "string class" (Some 7) refusal;
  let refusal =
    read_refused "bigint" {|{"vars":["x"],"states":[],"loop":{"#bigint":"1"}}|}
  in
  require "bigint kind" (refusal.Reader.kind = Reader.Loop_shape);
  let trace = read_ok {|{"vars":["x"],"states":[],"loop":3}|} in
  require_string "loop text" "3" (Option.get trace.Reader.loop);
  "integer only, exposed as text"

let params_cells () =
  let refusal =
    read_refused "not array" {|{"vars":["x"],"states":[],"params":1}|}
  in
  require "not array kind" (refusal.Reader.kind = Reader.Params_shape);
  require_path "not array path" "params" refusal;
  require_class "not array class" (Some 8) refusal;
  let refusal =
    read_refused "element" {|{"vars":["x"],"states":[],"params":["a",2]}|}
  in
  require "element kind" (refusal.Reader.kind = Reader.Param_element);
  require_path "element path" "params/1" refusal;
  require_class "element class" (Some 8) refusal;
  let trace = read_ok {|{"vars":["x"],"states":[],"params":["a",""]}|} in
  require "params data" (trace.Reader.params = Some [ "a"; "" ]);
  let trace = read_ok {|{"vars":["x"],"states":[]}|} in
  require "params absent" (trace.Reader.params = None);
  "empty, non-empty and element rules"

let trace_meta_cells () =
  let refusal =
    read_refused "not object" {|{"vars":["x"],"states":[],"#meta":[]}|}
  in
  require "meta kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "meta path" "#meta" refusal;
  require_class "meta class" (Some 2) refusal;
  let trace = read_ok {|{"vars":["x"],"states":[]}|} in
  require "no meta" (trace.Reader.meta = None);
  let refusal =
    read_refused "trace meta first"
      {|{"vars":["x"],"states":[{"#meta":true,"x":true}],"#meta":[]}|}
  in
  require "precedence kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_path "precedence path" "#meta" refusal;
  "optional object"

let extras_cells () =
  let input =
    {|{"vars":["x"],"states":[],"alpha":{"#bigint":"1"},"beta":[true]}|}
  in
  let trace = read_ok input in
  require_string_list "names" [ "alpha"; "beta" ] (Reader.extra_names trace);
  require_int "carried" 2 (List.length trace.Reader.extras);
  let extra = fst (List.nth trace.Reader.extras 0) in
  require_string "first name" "alpha" extra;
  "unread, in input order"

let duplicate_trace_cells () =
  let refusal =
    read_refused "top" {|{"vars":["x"],"vars":["y"],"states":[]}|}
  in
  require "top kind" (refusal.Reader.kind = Reader.Duplicate_member);
  require_path "top path" "vars" refusal;
  require_class "top class" (Some 2) refusal;
  let refusal =
    read_refused "meta" {|{"vars":["x"],"states":[],"#meta":{"a":1,"a":2}}|}
  in
  require "meta kind" (refusal.Reader.kind = Reader.Duplicate_member);
  require_path "meta path" "#meta/a" refusal;
  let refusal =
    read_refused "state" {|{"vars":["x"],"states":[{"x":true,"x":false}]}|}
  in
  require "state kind" (refusal.Reader.kind = Reader.Duplicate_member);
  require_path "state path" "states/0/x" refusal;
  "refused at three trace depths"

let value_forms () =
  let checks =
    [
      ("true", "bool");
      ({|"café ◆"|}, "string");
      ({|{"#bigint":"-12"}|}, "bigint");
      ("[true,false]", "list");
      ({|{"#tup":[true]}|}, "tuple");
      ({|{"#set":[true]}|}, "set");
      ({|{"#map":[[true,false]]}|}, "map");
      ({|{"a":true}|}, "record");
      ({|{"tag":"Some","value":true}|}, "variant");
      ({|{"tag":"UNIT"}|}, "unit");
      ({|{"#unserializable":"reason"}|}, "unserializable");
    ]
  in
  List.iter
    (fun (input, expected) ->
      require_form input expected (decode_ok input input))
    checks;
  (match decode_ok "variant payload" {|{"tag":"Some","value":{"#set":[]}}|} with
  | Variant ("Some", Set []) -> ()
  | _ -> failwith "variant payload");
  (match decode_ok "map pair" {|{"#map":[["k",{"#bigint":"1"}]]}|} with
  | Map [ (String "k", Bigint "1") ] -> ()
  | _ -> failwith "map entry");
  "eleven forms plus payloads"

let bare_number_and_null () =
  let refusal = decode_refused "number" "5" in
  require "number kind" (refusal.Reader.kind = Reader.Bare_number);
  require_path "number path" "" refusal;
  require_class "number class" (Some 10) refusal;
  let refusal = decode_refused "null" "null" in
  require "null kind" (refusal.Reader.kind = Reader.Null_value);
  require_path "null path" "" refusal;
  require_class "null class" None refusal;
  let refusal = decode_refused "nested null" {|{"a":[null]}|} in
  require "nested kind" (refusal.Reader.kind = Reader.Null_value);
  require_path "nested path" "a/0" refusal;
  "null and number refused"

let hash_cells () =
  let refusal = decode_refused "unknown" {|{"#foo":true}|} in
  require "unknown kind" (refusal.Reader.kind = Reader.Hash_unknown);
  require_class "unknown class" (Some 9) refusal;
  let refusal = decode_refused "multiple" {|{"#set":[],"#tup":[]}|} in
  require "multiple kind" (refusal.Reader.kind = Reader.Hash_multiple);
  require_class "multiple class" (Some 9) refusal;
  let refusal = decode_refused "beside" {|{"#bigint":"1","x":2}|} in
  require "beside kind" (refusal.Reader.kind = Reader.Hash_beside_member);
  require_class "beside class" (Some 9) refusal;
  let refusal = decode_refused "record field" {|{"a":1,"#foo":2}|} in
  require "record field kind" (refusal.Reader.kind = Reader.Record_hash_field);
  require_class "record field class" (Some 9) refusal;
  "four hash rules, class 9"

let array_form_cells () =
  let refusal = decode_refused "set" {|{"#set":1}|} in
  require "set kind" (refusal.Reader.kind = Reader.Set_shape);
  require_class "set class" (Some 10) refusal;
  let refusal = decode_refused "tup" {|{"#tup":{}}|} in
  require "tup kind" (refusal.Reader.kind = Reader.Tuple_shape);
  require_class "tup class" (Some 10) refusal;
  let refusal = decode_refused "map" {|{"#map":1}|} in
  require "map kind" (refusal.Reader.kind = Reader.Map_shape);
  require_class "map class" (Some 10) refusal;
  let refusal = decode_refused "map entry" {|{"#map":[[true,false],[3]]}|} in
  require "entry kind" (refusal.Reader.kind = Reader.Map_shape);
  require_path "entry path" "1" refusal;
  require_class "entry class" (Some 10) refusal;
  let refusal = decode_refused "set element" {|{"#set":[null]}|} in
  require "set element kind" (refusal.Reader.kind = Reader.Null_value);
  require_path "set element path" "0" refusal;
  let refusal = decode_refused "map entry null" {|{"#map":[null]}|} in
  require "map entry null kind" (refusal.Reader.kind = Reader.Map_shape);
  require_path "map entry null path" "0" refusal;
  "array shapes, class 10"

let integer_text_cells () =
  let refusal = decode_refused "junk" {|{"#bigint":"12a"}|} in
  require "junk kind" (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_text "junk text" "12a" refusal;
  require_class "junk class" None refusal;
  let refusal = decode_refused "plus" {|{"#bigint":"+1"}|} in
  require "plus kind" (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_text "plus text" "+1" refusal;
  let refusal = decode_refused "non-string" {|{"#bigint":5}|} in
  require "non-string kind"
    (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_text "non-string text" "5" refusal;
  require_class "non-string class" None refusal;
  let refusal = decode_refused "zeros" {|{"#bigint":"007"}|} in
  require "zeros kind" (refusal.Reader.kind = Reader.Non_canonical_integer_text);
  require_text "zeros text" "007" refusal;
  require_class "zeros class" None refusal;
  let refusal = decode_refused "two zeros" {|{"#bigint":"00"}|} in
  require "two zeros kind"
    (refusal.Reader.kind = Reader.Non_canonical_integer_text);
  let refusal = decode_refused "minus zero" {|{"#bigint":"-0"}|} in
  require "minus zero kind"
    (refusal.Reader.kind = Reader.Non_canonical_integer_text);
  require_text "minus zero text" "-0" refusal;
  require_string "zero accepted" "0"
    (bigint_text (decode_ok "zero" {|{"#bigint":"0"}|}));
  require_string "negative accepted" "-12"
    (bigint_text (decode_ok "negative" {|{"#bigint":"-12"}|}));
  require_string "long accepted" "1234567890123456789"
    (bigint_text (decode_ok "long" {|{"#bigint":"1234567890123456789"}|}));
  "grammar, then standalone canonicality"

let duplicates_value_cells () =
  let refusal = decode_refused "root" {|{"a":true,"a":false}|} in
  require "root kind" (refusal.Reader.kind = Reader.Duplicate_member);
  require_path "root path" "a" refusal;
  require_class "root class" (Some 2) refusal;
  let refusal = decode_refused "nested" {|{"a":{"b":true,"b":false}}|} in
  require_path "nested path" "a/b" refusal;
  let refusal = decode_refused "deep" {|{"a":[{"b":true,"b":false}]}|} in
  require_path "deep path" "a/0/b" refusal;
  "three depths in the value decode"

(* The duplicate walk's cost class. The cell measures one wide object decode
   and prints the number; it asserts no timing. A quadratic scan and a linear
   scan differ by orders of magnitude at this width. *)
let perf_duplicate_scan () =
  let members = 20000 in
  let buffer = Buffer.create (members * 16) in
  Buffer.add_char buffer '{';
  for index = 0 to members - 1 do
    if index > 0 then Buffer.add_char buffer ',';
    Printf.bprintf buffer {|"k%d":true|} index
  done;
  Buffer.add_char buffer '}';
  let tree = parse_ok (Buffer.contents buffer) in
  let start = Unix.gettimeofday () in
  (match Reader.decode_value tree with
  | Reader.Completed _ -> ()
  | Reader.Refused refusal ->
      failwith ("unexpected refusal: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith (Printf.sprintf "unexpected stop at node %d" visit.Reader.count));
  let seconds = Unix.gettimeofday () -. start in
  Printf.sprintf "%d members, %.6f s" members seconds

(* The depth bound on the read path. A node at depth 1024 is
   refused; a node at depth 1023 is accepted. *)
let nested_input depth = String.make depth '[' ^ "true" ^ String.make depth ']'

let depth_bound_cells () =
  let refusal = read_refused "1024 deep" (nested_input 1024) in
  require "kind" (refusal.Reader.kind = Reader.Max_depth);
  require_class "class" None refusal;
  require "path" (refusal.Reader.path = None);
  require "offset" (Option.is_some refusal.Reader.offset);
  let tree = parse_ok (nested_input 1023) in
  (match Reader.decode_value tree with
  | Reader.Completed _ -> ()
  | Reader.Refused refusal -> failwith ("1023 deep refused: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith
        (Printf.sprintf "1023 deep stopped at node %d" visit.Reader.count));
  let refusal = read_refused "20000 deep" (nested_input 20000) in
  require "20000 kind" (refusal.Reader.kind = Reader.Max_depth);
  let deep_tree =
    match Itf.Json.parse ~max_depth:None (nested_input 1025) with
    | Itf.Json.Completed tree -> tree
    | Itf.Json.Refused _ -> failwith "unbounded parse refused"
    | Itf.Json.Stopped visit ->
        failwith (Printf.sprintf "unbounded parse stopped at %d" visit.count)
  in
  (match Reader.decode_value deep_tree with
  | Reader.Refused refusal ->
      require "decode kind" (refusal.Reader.kind = Reader.Max_depth)
  | Reader.Completed _ -> failwith "1025 deep decoded under the default bound"
  | Reader.Stopped visit ->
      failwith (Printf.sprintf "1025 deep stopped at %d" visit.Reader.count));
  (match Reader.decode_value ~max_depth:None deep_tree with
  | Reader.Completed _ -> ()
  | Reader.Refused refusal -> failwith ("opt-out refused: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith (Printf.sprintf "opt-out stopped at %d" visit.Reader.count));
  "1024 refused, 1023 accepted, 20000 refused, opt-out accepts 1025"

(* A container that repeats on the current path is a cycle. The
   parsed tree type is public, so a cyclic tree is expressible and the reader
   refuses it on the decode path. *)
let cyclic_tree () =
  let rec node =
    {
      Json_ast.offset = 0;
      path = Json_ast.Origin;
      node = Json_ast.Array [ node ];
    }
  in
  node

let cycle_cells () =
  let refusal =
    match Reader.decode_value (cyclic_tree ()) with
    | Reader.Refused refusal -> refusal
    | Reader.Completed _ -> failwith "cyclic tree decoded"
    | Reader.Stopped visit ->
        failwith (Printf.sprintf "cyclic tree stopped at %d" visit.Reader.count)
  in
  require "decode kind" (refusal.Reader.kind = Reader.Cycle);
  require_class "decode class" None refusal;
  (match Reader.decode_value ~max_depth:None (cyclic_tree ()) with
  | Reader.Refused refusal ->
      require "opt-out kind" (refusal.Reader.kind = Reader.Cycle)
  | Reader.Completed _ -> failwith "opt-out accepted a cyclic tree"
  | Reader.Stopped visit ->
      failwith (Printf.sprintf "opt-out stopped at %d" visit.Reader.count));
  let trace =
    match
      Reader.make_trace ~vars:[ "x" ] ~states:[] ~meta:(cyclic_tree ()) ()
    with
    | Ok trace -> trace
    | Error refusal -> failwith ("trace refused: " ^ describe refusal)
  in
  (match Writer.write_trace trace with
  | Error error -> require "write kind" (error.Value.kind = Value.Cycle)
  | Ok _ -> failwith "cyclic meta written");
  "decode and write refuse a cyclic tree"

(* The depth bound on the write path, counted in value nesting. *)
let rec nested_value depth =
  if depth = 0 then Value.unit else Value.list [ nested_value (depth - 1) ]

let write_depth_cells () =
  (match Writer.write_value (nested_value 1024) with
  | Error error -> require "kind" (error.Value.kind = Value.Max_depth)
  | Ok _ -> failwith "1024-deep value written under the default bound");
  (match Writer.write_value (nested_value 1023) with
  | Ok _ -> ()
  | Error error ->
      failwith ("1023-deep write refused: " ^ Value.kind_name error.kind));
  (match Writer.write_value ~max_depth:None (nested_value 1024) with
  | Ok _ -> ()
  | Error error ->
      failwith ("opt-out write refused: " ^ Value.kind_name error.kind));
  let state =
    { Reader.meta = None; index = None; values = [ ("x", nested_value 1024) ] }
  in
  let trace =
    match Reader.make_trace ~vars:[ "x" ] ~states:[ state ] () with
    | Ok trace -> trace
    | Error refusal -> failwith ("trace refused: " ^ describe refusal)
  in
  (match Writer.write_trace trace with
  | Error error -> require "state kind" (error.Value.kind = Value.Max_depth)
  | Ok _ -> failwith "deep state value written under the default bound");
  "1024 refused, 1023 accepted, opt-out accepts 1024"

(* The construction door validates the extras names the writer emits. A name
   that repeats a reserved member, repeats another extras name or is not valid
   UTF-8 would make the writer emit a document the reader refuses. *)
let construction_extras_names () =
  let true_node = parse_ok "true" in
  let attempt extras =
    match Reader.make_trace ~vars:[ "x" ] ~states:[] ~extras () with
    | Ok _ -> None
    | Error refusal -> Some refusal
  in
  (match attempt [ ("vars", true_node) ] with
  | Some refusal ->
      require "reserved kind" (refusal.Reader.kind = Reader.Trace_shape);
      require "reserved path" (refusal.Reader.path = Some "vars")
  | None -> failwith "a reserved extras name built a trace");
  (match attempt [ ("e", true_node); ("e", true_node) ] with
  | Some refusal ->
      require "repeated kind" (refusal.Reader.kind = Reader.Trace_shape);
      require "repeated path" (refusal.Reader.path = Some "e")
  | None -> failwith "a repeated extras name built a trace");
  (match attempt [ (String.make 1 (Char.chr 0xff), true_node) ] with
  | Some refusal ->
      require "utf8 kind" (refusal.Reader.kind = Reader.Invalid_utf8)
  | None -> failwith "an invalid UTF-8 extras name built a trace");
  (match attempt [ ("e", true_node) ] with
  | None -> ()
  | Some refusal ->
      failwith ("a legal extras name was refused: " ^ describe refusal));
  "reserved, repeated and non-UTF-8 names refused; a legal name builds"

let parse_value_split () =
  let input = {|{"outside":{"a":true,"a":false},"kept":true}|} in
  let tree = parse_ok input in
  let members =
    match tree.Json_ast.node with
    | Json_ast.Object members -> members
    | _ -> failwith "expected an object"
  in
  require_int "root members" 2 (List.length members);
  let outside =
    List.find_map
      (fun (member : Json_ast.member) ->
        if member.key = "outside" then Some member.value else None)
      members
  in
  let outside =
    match outside with
    | Some value -> value
    | None -> failwith "missing outside"
  in
  let outside_members =
    match outside.Json_ast.node with
    | Json_ast.Object members -> members
    | _ -> failwith "expected an object"
  in
  require_string_list "parse retains duplicates" [ "a"; "a" ]
    (List.map (fun (member : Json_ast.member) -> member.key) outside_members);
  let refusal =
    match Reader.decode_value outside with
    | Reader.Refused refusal -> refusal
    | Reader.Completed _ -> failwith "decode: expected a refusal"
    | Reader.Stopped visit ->
        failwith
          (Printf.sprintf "decode: expected a refusal, got a stop at node %d"
             visit.Reader.count)
  in
  require "decode kind" (refusal.Reader.kind = Reader.Duplicate_member);
  require_path "decode path" "outside/a" refusal;
  "parse keeps, value decode refuses the subtree"

let integer_shape_cells () =
  let valid =
    {|{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":[{"#bigint":"00000000000001"},{"#bigint":"01"}]}|}
  in
  let fields = record_fields (decode_ok "valid" valid) in
  require_string_list "field order" [ "s"; "e"; "c" ] (List.map fst fields);
  require_string "s text" "1" (bigint_text (List.assoc "s" fields));
  require_string "chunk one" "00000000000001"
    (bigint_text (List.hd (list_items (List.assoc "c" fields))));
  require_string "chunk two" "01"
    (bigint_text (List.nth (list_items (List.assoc "c" fields)) 1));
  let reordered = {|{"c":[],"s":{"#bigint":"-0"},"e":{"#bigint":"0"}}|} in
  let fields = record_fields (decode_ok "reordered" reordered) in
  require_string_list "canonical order" [ "s"; "e"; "c" ] (List.map fst fields);
  require_string "member text verbatim" "-0"
    (bigint_text (List.assoc "s" fields));
  "ordered record, verbatim member text"

let integer_shape_refusals () =
  let wrong_s = {|{"s":{"#tup":[]},"e":{"#bigint":"0"},"c":[]}|} in
  let refusal = decode_refused "wrong s" wrong_s in
  require "wrong s kind" (refusal.Reader.kind = Reader.Structural_bigint_shape);
  require_path "wrong s path" "s" refusal;
  require_class "wrong s class" None refusal;
  let refusal =
    decode_refused "wrong c"
      {|{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":{"#tup":[]}}|}
  in
  require "wrong c kind" (refusal.Reader.kind = Reader.Structural_bigint_shape);
  require_path "wrong c path" "c" refusal;
  let refusal =
    decode_refused "wrong element"
      {|{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":[{"#tup":[]}]}|}
  in
  require_path "wrong element path" "c/0" refusal;
  let refusal =
    decode_refused "bare c" {|{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":5}|}
  in
  require "bare c kind" (refusal.Reader.kind = Reader.Bare_number);
  require_path "bare c path" "c" refusal;
  let refusal =
    decode_refused "null s" {|{"s":null,"e":{"#bigint":"0"},"c":[]}|}
  in
  require "null s kind" (refusal.Reader.kind = Reader.Null_value);
  require_path "null s path" "s" refusal;
  let refusal =
    decode_refused "null chunk"
      {|{"s":{"#bigint":"1"},"e":{"#bigint":"0"},"c":[null]}|}
  in
  require "null chunk kind" (refusal.Reader.kind = Reader.Null_value);
  require_path "null chunk path" "c/0" refusal;
  let refusal =
    decode_refused "overlap"
      {|{"s":{"#bigint":"1","x":2},"e":{"#bigint":"0"},"c":[]}|}
  in
  require "overlap kind" (refusal.Reader.kind = Reader.Hash_beside_member);
  require_path "overlap path" "s" refusal;
  require_class "overlap class" (Some 9) refusal;
  let refusal =
    decode_refused "non-decimal member"
      {|{"s":{"#bigint":"+1"},"e":{"#bigint":"0"},"c":[]}|}
  in
  require "non-decimal kind"
    (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_path "non-decimal path" "s" refusal;
  require_text "non-decimal text" "+1" refusal;
  "structure after the value-form rules"

let integer_shape_forwarding () =
  let four = {|{"s":{"#tup":[]},"e":{"#bigint":"0"},"c":[],"d":true}|} in
  let fields = record_fields (decode_ok "four" four) in
  require_int "four fields" 4 (List.length fields);
  require_form "forwarded s" "tuple" (List.assoc "s" fields);
  let two = {|{"s":{"#tup":[]},"e":{"#bigint":"0"}}|} in
  let fields = record_fields (decode_ok "two" two) in
  require_int "two fields" 2 (List.length fields);
  "three names plus extra, fewer than three"

let variant_unit_cells () =
  (match decode_ok "variant" {|{"tag":"Some","value":{"#bigint":"1"}}|} with
  | Variant ("Some", Bigint "1") -> ()
  | _ -> failwith "variant reading");
  (match
     Reader.decode_value (parse_ok {|{"tag":{"#bigint":"1"},"value":false}|})
   with
  | Reader.Completed (Record fields) ->
      require_string_list "record with non-string tag" [ "tag"; "value" ]
        (List.map fst fields)
  | Reader.Completed value ->
      failwith ("expected a record, got " ^ form_name value)
  | Reader.Refused refusal ->
      failwith ("unexpected refusal: " ^ describe refusal)
  | Reader.Stopped visit ->
      failwith (Printf.sprintf "unexpected stop at node %d" visit.Reader.count));
  let fields =
    record_fields
      (decode_ok "non-string tag record" {|{"tag":true,"value":false}|})
  in
  require_string_list "record fields" [ "tag"; "value" ] (List.map fst fields);
  let fields = record_fields (decode_ok "tag alone string" {|{"tag":"x"}|}) in
  require_string_list "tag alone string fields" [ "tag" ] (List.map fst fields);
  let fields = record_fields (decode_ok "tag alone bool" {|{"tag":true}|}) in
  require_string_list "tag alone bool fields" [ "tag" ] (List.map fst fields);
  (match List.assoc "tag" fields with
  | Bool true -> ()
  | _ -> failwith "tag alone bool value");
  let fields =
    record_fields (decode_ok "unit with extra" {|{"tag":"UNIT","x":true}|})
  in
  require_int "unit with extra" 2 (List.length fields);
  let refusal = decode_refused "null payload" {|{"tag":"v","value":null}|} in
  require "null payload kind" (refusal.Reader.kind = Reader.Null_value);
  require_path "null payload path" "value" refusal;
  "variant for string tags, unit for the exact UNIT object, record for any other tag object"

(* A one-member tag object whose value is not the string UNIT stays a record
   (specs/value_forms.qnt line 218; specs/boundary.qnt lines 458 to 464). The
   Janet member accepts the same shape, so the read and the round trip agree.
   Cell input: the B2 F-1 document. *)
let record_tag_only_round_trip () =
  let input = {|{"vars":["x"],"states":[{"x":{"tag":true}}]}|} in
  let trace = read_ok input in
  (match trace.Reader.states with
  | [ { Reader.values = [ ("x", Record fields) ]; _ } ] -> (
      require_string_list "F-1 fields" [ "tag" ] (List.map fst fields);
      match List.assoc "tag" fields with
      | Bool true -> ()
      | _ -> failwith "F-1 tag value")
  | _ -> failwith "F-1 state shape");
  let write trace =
    match Writer.write_trace trace with
    | Ok text -> text
    | Error error ->
        failwith ("write refused: " ^ Value.kind_name error.Value.kind)
  in
  let bytes = write trace in
  let reread = read_ok bytes in
  require_string "first write" {|{"states":[{"x":{"tag":true}}],"vars":["x"]}|}
    bytes;
  require "round-trip stability" (write reread = bytes);
  let string_input = {|{"vars":["x"],"states":[{"x":{"tag":"x"}}]}|} in
  let string_trace = read_ok string_input in
  (match string_trace.Reader.states with
  | [ { Reader.values = [ ("x", Record [ ("tag", String "x") ]) ]; _ } ] -> ()
  | _ -> failwith "string tag record");
  let string_bytes = write string_trace in
  require "string tag round-trip"
    (write (read_ok string_bytes) = string_bytes);
  "one-member tag objects with a non-UNIT value read as records and round-trip"

let unserializable_cells () =
  let refusal = decode_refused "non-string" {|{"#unserializable":5}|} in
  require "non-string kind" (refusal.Reader.kind = Reader.Unserializable_shape);
  require_class "non-string class" None refusal;
  (match decode_ok "text" {|{"#unserializable":"a reason"}|} with
  | Unserializable "a reason" -> ()
  | _ -> failwith "unserializable reading");
  "text payload accepted"

let class_map_cells () =
  let classed =
    [
      (Reader.Json_syntax, Some 1);
      (Reader.Invalid_utf8, Some 14);
      (Reader.Duplicate_member, Some 2);
      (Reader.Trace_shape, Some 2);
      (Reader.State_shape, Some 4);
      (Reader.Vars_name, Some 15);
      (Reader.State_meta, Some 6);
      (Reader.Loop_shape, Some 7);
      (Reader.Params_shape, Some 8);
      (Reader.Param_element, Some 8);
      (Reader.Hash_unknown, Some 9);
      (Reader.Hash_multiple, Some 9);
      (Reader.Hash_beside_member, Some 9);
      (Reader.Record_hash_field, Some 9);
      (Reader.Ambiguous_record_shape, None);
      (Reader.Bare_number, Some 10);
      (Reader.Set_shape, Some 10);
      (Reader.Tuple_shape, Some 10);
      (Reader.Map_shape, Some 10);
      (Reader.Null_value, None);
      (Reader.Non_decimal_integer_text, None);
      (Reader.Non_canonical_integer_text, None);
      (Reader.Structural_bigint_shape, None);
      (Reader.Unserializable_shape, None);
    ]
  in
  List.iter
    (fun (kind, expected) ->
      let actual = Reader.class_number kind in
      if actual <> expected then
        failwith
          (Printf.sprintf "%s: expected %s" (Reader.kind_name kind)
             (match expected with Some n -> string_of_int n | None -> "none")))
    classed;
  "format classes carried, split classes free"

let byte_input_cells () =
  let input =
    {|{"vars":["x"],"states":[{"x":"Jérôme ◆"}],"#meta":{"source":"é"}}|}
  in
  let trace = read_ok input in
  let state = List.hd trace.Reader.states in
  (match List.assoc "x" state.Reader.values with
  | String text -> require_string "utf8 value" "Jérôme ◆" text
  | _ -> failwith "expected a string value");
  let refusal = read_refused "invalid utf8" "\"\x80\"" in
  require "utf8 kind" (refusal.Reader.kind = Reader.Invalid_utf8);
  require_class "utf8 class" (Some 14) refusal;
  require_int "utf8 offset" 1 (Option.get refusal.Reader.offset);
  require "utf8 path" (refusal.Reader.path = None);
  let refusal = read_refused "syntax" "{\"vars\":" in
  require "syntax kind" (refusal.Reader.kind = Reader.Json_syntax);
  require_class "syntax class" (Some 1) refusal;
  require "syntax path" (refusal.Reader.path = None);
  require "syntax offset" (Option.is_some refusal.Reader.offset);
  "UTF-8 preserved, parse refusals located"

(* IVF-002: a state must cover every declared variable. *)
let state_omits_declared () =
  let input = {|{"vars":["count"],"states":[{"#meta":{"index":0}}]}|} in
  let refusal = read_refused "state omits a declared variable" input in
  require "kind" (refusal.Reader.kind = Reader.Trace_shape);
  require_class "class" (Some 2) refusal;
  require_path "path" "states/0/count" refusal;
  "a state that omits a declared variable is a trace-shape refusal"

(* IVF-003: the wire-form integers carry canonical decimal text. A
   non-canonical lexeme and a non-decimal lexeme are class-free text refusals. *)
let wire_form_text () =
  let refusal =
    read_refused "loop -0" {|{"vars":["x"],"states":[],"loop":-0}|}
  in
  require "loop -0 kind"
    (refusal.Reader.kind = Reader.Non_canonical_integer_text);
  require_class "loop -0 class" None refusal;
  require_path "loop -0 path" "loop" refusal;
  let refusal =
    read_refused "index -0"
      {|{"vars":["x"],"states":[{"#meta":{"index":-0},"x":true}]}|}
  in
  require "index -0 kind"
    (refusal.Reader.kind = Reader.Non_canonical_integer_text);
  require_class "index -0 class" None refusal;
  require_path "index -0 path" "states/0/#meta/index" refusal;
  let refusal =
    read_refused "loop non-decimal" {|{"vars":["x"],"states":[],"loop":1.5}|}
  in
  require "loop non-decimal kind"
    (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_class "loop non-decimal class" None refusal;
  require_path "loop non-decimal path" "loop" refusal;
  let refusal =
    read_refused "index non-decimal"
      {|{"vars":["x"],"states":[{"#meta":{"index":1.5},"x":true}]}|}
  in
  require "index non-decimal kind"
    (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_class "index non-decimal class" None refusal;
  require_path "index non-decimal path" "states/0/#meta/index" refusal;
  "wire-form integers are canonical decimal text, class-free"

(* IVF-004: a member text defect is reported before a structural defect. *)
let shape_text_before_structural () =
  let input =
    {|{"vars":["x"],"states":[{"x":{"s":true,"e":{"#bigint":"12a"},"c":[]}}]}|}
  in
  let refusal = read_refused "both defects" input in
  require "kind" (refusal.Reader.kind = Reader.Non_decimal_integer_text);
  require_path "path" "states/0/x/e" refusal;
  require_class "class" None refusal;
  "a member text defect is reported before the structural refusal"

let () =
  cell "trace: every member carried" full_trace;
  cell "trace: top level object" trace_not_object;
  cell "trace: vars rules" vars_cells;
  cell "trace: states rules" states_cells;
  cell "trace: state meta and index" state_meta_cells;
  cell "trace: loop shape" loop_cells;
  cell "trace: params data and element" params_cells;
  cell "trace: metadata shape" trace_meta_cells;
  cell "trace: members beyond the five" extras_cells;
  cell "trace: duplicate members" duplicate_trace_cells;
  cell "value: eleven forms" value_forms;
  cell "value: null and bare number" bare_number_and_null;
  cell "value: hash rules" hash_cells;
  cell "value: set, tuple and map shapes" array_form_cells;
  cell "value: integer text" integer_text_cells;
  cell "value: duplicate members at three depths" duplicates_value_cells;
  cell "perf: duplicate scan over a wide record" perf_duplicate_scan;
  cell "depth: 1024 refused and 1023 accepted" depth_bound_cells;
  cell "cycle: repeated container refused" cycle_cells;
  cell "write depth: 1024 refused and 1023 accepted" write_depth_cells;
  cell "construction: extras names refused" construction_extras_names;
  cell "value: decode a subtree after parse" parse_value_split;
  cell "value: integer shape reads as a record" integer_shape_cells;
  cell "value: integer shape refusals" integer_shape_refusals;
  cell "value: integer shape forwarding" integer_shape_forwarding;
  cell "value: variant and unit readings" variant_unit_cells;
  cell "value: one-member tag objects stay records" record_tag_only_round_trip;
  cell "value: unserializable" unserializable_cells;
  cell "refusals: class map" class_map_cells;
  cell "trace: state covers every declared variable" state_omits_declared;
  cell "trace: wire-form integer text" wire_form_text;
  cell "value: shape text precedes the structural verdict"
    shape_text_before_structural;
  cell "input: UTF-8 and JSON syntax" byte_input_cells;
  if !failures = 0 then Printf.printf "CELLS: 33 passed\n%!"
  else (
    Printf.printf "CELLS: %d failed\n%!" !failures;
    exit 1)
