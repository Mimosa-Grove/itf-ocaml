(* Acceptance cells for the JSON layer. Each cell prints its own result line;
   a run with no cell output is a failed runner. Licence: AGPL-3.0-or-later;
   see README.md. *)

open Itf
open Json_ast
module _ = Itf.Value
module _ = Itf.Reader
module _ = Itf.Writer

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

let kind_name (kind : Json.error_kind) =
  match kind with
  | Json.Invalid_utf8 -> "invalid_utf8"
  | Json.Truncated_input -> "truncated_input"
  | Json.Invalid_token -> "invalid_token"
  | Json.Invalid_escape -> "invalid_escape"
  | Json.Control_character -> "control_character"
  | Json.Invalid_number -> "invalid_number"
  | Json.Trailing_data -> "trailing_data"
  | Json.Empty_document -> "empty_document"
  | Json.Max_depth -> "max_depth"

let require_kind label expected actual =
  if expected <> actual then
    failwith
      (Printf.sprintf "%s: expected %s, got %s" label (kind_name expected)
         (kind_name actual))

let parse_ok input =
  match Json.parse input with
  | Json.Completed tree -> tree
  | Json.Refused error ->
      failwith
        (Printf.sprintf "unexpected refusal %s at byte %d"
           (kind_name error.kind) error.offset)
  | Json.Stopped visit ->
      failwith (Printf.sprintf "unexpected stop at node %d" visit.count)

let parse_error input =
  match Json.parse input with
  | Json.Refused error -> error
  | Json.Completed _ -> failwith "expected a refusal"
  | Json.Stopped visit ->
      failwith
        (Printf.sprintf "expected a refusal, got a stop at node %d" visit.count)

let object_members = function
  | { node = Object members; _ } -> members
  | _ -> failwith "expected an object"

let array_items = function
  | { node = Array items; _ } -> items
  | _ -> failwith "expected an array"

let string_value = function
  | { node = String value; _ } -> value
  | _ -> failwith "expected a string"

let number_value = function
  | { node = Number lexeme; _ } -> lexeme
  | _ -> failwith "expected a number"

let member key tree =
  match
    List.find_opt (fun member -> member.key = key) (object_members tree)
  with
  | Some member -> member
  | None -> failwith (Printf.sprintf "missing member %S" key)

let member_names tree =
  List.map (fun member -> member.key) (object_members tree)

let numbers tree =
  List.filter_map
    (fun member ->
      match member.value.node with Number lexeme -> Some lexeme | _ -> None)
    (object_members tree)

let truncated_input () =
  let refusal = parse_error "{\"a\":" in
  require_kind "first kind" Json.Truncated_input refusal.kind;
  require_int "first offset" 5 refusal.offset;
  let refusal = parse_error "{\"a\":1" in
  require_kind "second kind" Json.Truncated_input refusal.kind;
  require_int "second offset" 6 refusal.offset;
  let refusal = parse_error "1." in
  require_kind "number kind" Json.Truncated_input refusal.kind;
  require_int "number offset" 2 refusal.offset;
  "three end-of-input points"

let bad_token () =
  let refusal = parse_error "{\"a\" 1}" in
  require_kind "missing colon" Json.Invalid_token refusal.kind;
  require_int "missing colon offset" 5 refusal.offset;
  let refusal = parse_error "@" in
  require_kind "stray character" Json.Invalid_token refusal.kind;
  require_int "stray character offset" 0 refusal.offset;
  let refusal = parse_error "{1:2}" in
  require_kind "bad member name" Json.Invalid_token refusal.kind;
  require_int "bad member name offset" 1 refusal.offset;
  "three token refusals"

let bad_escape () =
  let refusal = parse_error "\"a\\q\"" in
  require_kind "escape kind" Json.Invalid_escape refusal.kind;
  require_int "escape offset" 2 refusal.offset;
  "refused at the backslash"

let invalid_number () =
  let refusal = parse_error "1.e2" in
  require_kind "fraction kind" Json.Invalid_number refusal.kind;
  require_int "fraction offset" 0 refusal.offset;
  let refusal = parse_error "-" in
  require_kind "sign only kind" Json.Truncated_input refusal.kind;
  require_int "sign only offset" 1 refusal.offset;
  let refusal = parse_error "01" in
  require_kind "leading zero kind" Json.Trailing_data refusal.kind;
  require_int "leading zero offset" 1 refusal.offset;
  "three number refusals"

let empty_and_trailing () =
  let refusal = parse_error "" in
  require_kind "empty kind" Json.Empty_document refusal.kind;
  require_int "empty offset" 0 refusal.offset;
  let refusal = parse_error "   " in
  require_kind "blank kind" Json.Empty_document refusal.kind;
  require_int "blank offset" 3 refusal.offset;
  let refusal = parse_error "1 2" in
  require_kind "trailing kind" Json.Trailing_data refusal.kind;
  require_int "trailing offset" 2 refusal.offset;
  "empty and trailing data"

let planted_error_offset () =
  let refusal = parse_error "{\"a\":1,\"b\":tru}" in
  require_kind "planted kind" Json.Invalid_token refusal.kind;
  require_int "planted offset" 11 refusal.offset;
  let tree = parse_ok "{\"a\": 1}" in
  require_int "object offset" 0 tree.offset;
  let field = member "a" tree in
  require_int "key offset" 1 field.key_offset;
  require_int "value offset" 6 field.value.offset;
  "refusal and node offsets agree"

let node_path () =
  let tree = parse_ok "{\"a\":[1]}" in
  let number = List.hd (array_items (member "a" tree).value) in
  require (Json_ast.segments number.path = [ Key "a"; Index 0 ]) "number path";
  require_string "rendered path" "a/0" (Json_ast.path_to_string number.path);
  require_int "number offset" 6 number.offset;
  "path recorded at parse time"

let duplicates_three_depths () =
  let input =
    "{\"a\":1,\"a\":2,\"o\":{\"b\":1,\"b\":2},\"arr\":[{\"c\":1,\"c\":2,\"c\":3}]}"
  in
  let tree = parse_ok input in
  require_string "root order" "a,a,o,arr"
    (String.concat "," (member_names tree));
  require_string "root values" "1,2" (String.concat "," (numbers tree));
  let nested = (member "o" tree).value in
  require_string "nested order" "b,b" (String.concat "," (member_names nested));
  require_string "nested values" "1,2" (String.concat "," (numbers nested));
  let deep = List.hd (array_items (member "arr" tree).value) in
  require_string "deep order" "c,c,c" (String.concat "," (member_names deep));
  require_string "deep values" "1,2,3" (String.concat "," (numbers deep));
  "duplicates retained, order preserved, no refusal"

let utf8_acceptance () =
  let tree = parse_ok "\"café ◆ ⋄\"" in
  require_string "decoded text" "café ◆ ⋄" (string_value tree);
  let tree = parse_ok {|{"name":"Jérôme","symbol":"◆"}|} in
  require_string "nested text" "Jérôme"
    (string_value (member "name" tree).value);
  "multi-byte content accepted"

let utf8_refusal () =
  let refusal = parse_error "\"\x80\"" in
  require_kind "continuation kind" Json.Invalid_utf8 refusal.kind;
  require_int "continuation offset" 1 refusal.offset;
  let refusal = parse_error "\xC0\xAF" in
  require_kind "overlong kind" Json.Invalid_utf8 refusal.kind;
  require_int "overlong offset" 0 refusal.offset;
  let refusal = parse_error "\xE2\x99" in
  require_kind "truncated sequence kind" Json.Invalid_utf8 refusal.kind;
  require_int "truncated sequence offset" 0 refusal.offset;
  "invalid bytes refused with offsets"

let number_lexemes () =
  let input =
    {|{"big":123456789012345678901234567890,"exp":1e400,"neg":-0,"frac":-1.5e-10,"zero":0}|}
  in
  let tree = parse_ok input in
  let check key expected =
    require_string key expected (number_value (member key tree).value)
  in
  check "big" "123456789012345678901234567890";
  check "exp" "1e400";
  check "neg" "-0";
  check "frac" "-1.5e-10";
  check "zero" "0";
  "lexemes verbatim, no float round-trip"

let string_escapes () =
  let tree = parse_ok {|"\"\\\/\b\f\n\r\t"|} in
  require_string "short escapes" "\"\\/\b\012\n\r\t" (string_value tree);
  let tree = parse_ok {|"\u0041\u00e9\u25c6\ud83d\ude00"|} in
  require_string "unicode escapes" "Aé◆😀" (string_value tree);
  let refusal = parse_error "\"a\nb\"" in
  require_kind "raw control kind" Json.Control_character refusal.kind;
  require_int "raw control offset" 2 refusal.offset;
  "short, unicode and control escapes"

let parse_only_entry () =
  let input = {|{"dup":1,"dup":2,"n":123456789012345678901234567890}|} in
  let tree = parse_ok input in
  require_string "members" "dup,dup,n" (String.concat "," (member_names tree));
  require_string "values" "1,2,123456789012345678901234567890"
    (String.concat "," (numbers tree));
  "parse returns the tree only; no value decode ran"

let () =
  cell "syntax: truncated input" truncated_input;
  cell "syntax: bad token" bad_token;
  cell "syntax: bad escape" bad_escape;
  cell "syntax: invalid number" invalid_number;
  cell "syntax: empty and trailing data" empty_and_trailing;
  cell "offset: planted error and node offsets" planted_error_offset;
  cell "offset: JSON path" node_path;
  cell "duplicates: three depths, order preserved" duplicates_three_depths;
  cell "utf8: multi-byte acceptance" utf8_acceptance;
  cell "utf8: invalid bytes refused" utf8_refusal;
  cell "numbers: lexeme preservation" number_lexemes;
  cell "strings: escape handling" string_escapes;
  cell "parse: separate from value decode" parse_only_entry;
  if !failures = 0 then Printf.printf "CELLS: 13 passed\n%!"
  else (
    Printf.printf "CELLS: %d failed\n%!" !failures;
    exit 1)
