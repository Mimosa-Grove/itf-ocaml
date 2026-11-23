(* Canonical writer: ADR-015 forms with no insignificant whitespace, minimal
   string escaping and a defined order for the unordered forms. The input is a
   validated value, never raw JSON. Licence: AGPL-3.0-or-later; see README.md. *)

let ( let* ) = Result.bind
let refuse kind text = Error { Value.kind; text; offset = None }

(* JSON requires an escape for the quote, the reverse solidus and the control
   characters below 0x20. The short escapes cover five of those; every other
   control character takes the lower-case \u form. Bytes above 0x7f pass
   through as UTF-8, and DEL is not a control character to JSON. *)
let escaped (text : string) =
  let buffer = Buffer.create (String.length text + 2) in
  let add_control code =
    Buffer.add_string buffer "\\u";
    Buffer.add_string buffer (Printf.sprintf "%04x" code)
  in
  Buffer.add_char buffer '"';
  String.iter
    (fun character ->
      let code = Char.code character in
      if code = 0x22 then Buffer.add_string buffer "\\\""
      else if code = 0x5c then Buffer.add_string buffer "\\\\"
      else if code < 0x20 then
        match code with
        | 0x08 -> Buffer.add_string buffer "\\b"
        | 0x09 -> Buffer.add_string buffer "\\t"
        | 0x0a -> Buffer.add_string buffer "\\n"
        | 0x0c -> Buffer.add_string buffer "\\f"
        | 0x0d -> Buffer.add_string buffer "\\r"
        | code -> add_control code
      else Buffer.add_char buffer character)
    text;
  Buffer.add_char buffer '"';
  Buffer.contents buffer

let json_string (text : string) : (string, Value.error) result =
  match Utf8.first_invalid text with
  | None -> Ok (escaped text)
  | Some _ -> refuse Value.Invalid_utf8 text

let rec sequence render items =
  match items with
  | [] -> Ok []
  | item :: rest -> (
      match render item with
      | Error _ as error -> error
      | Ok text -> (
          match sequence render rest with
          | Error _ as error -> error
          | Ok texts -> Ok (text :: texts)))

let joined render items =
  match sequence render items with
  | Error _ as error -> error
  | Ok texts -> Ok (String.concat "," texts)

let rec render_value (value : Value.t) : (string, Value.error) result =
  match value with
  | Value.Bool true -> Ok "true"
  | Value.Bool false -> Ok "false"
  | Value.String text -> json_string text
  | Value.Bigint text ->
      if Value.is_canonical_text text then
        Ok ("{\"#bigint\":" ^ escaped text ^ "}")
      else refuse Value.Non_canonical_integer_text text
  | Value.List items ->
      let* body = joined render_value items in
      Ok ("[" ^ body ^ "]")
  | Value.Tuple items ->
      let* body = joined render_value items in
      Ok ("{\"#tup\":[" ^ body ^ "]}")
  | Value.Set items ->
      let* rendered = sequence render_value items in
      let ordered = List.sort String.compare rendered in
      Ok ("{\"#set\":[" ^ String.concat "," ordered ^ "]}")
  | Value.Map entries ->
      let* rendered = sequence render_entry entries in
      let ordered =
        List.sort
          (fun (key_a, value_a) (key_b, value_b) ->
            let order = String.compare key_a key_b in
            if order <> 0 then order else String.compare value_a value_b)
          rendered
      in
      let body =
        String.concat ","
          (List.map (fun (key, value) -> "[" ^ key ^ "," ^ value ^ "]") ordered)
      in
      Ok ("{\"#map\":[" ^ body ^ "]}")
  | Value.Record fields ->
      let* body = joined render_field fields in
      Ok ("{" ^ body ^ "}")
  | Value.Variant (tag, payload) ->
      let* tag_text = json_string tag in
      let* payload_text = render_value payload in
      Ok ("{\"tag\":" ^ tag_text ^ ",\"value\":" ^ payload_text ^ "}")
  | Value.Unit -> Ok "{\"tag\":\"UNIT\"}"
  | Value.Unserializable text ->
      let* text_text = json_string text in
      Ok ("{\"#unserializable\":" ^ text_text ^ "}")

and render_field (name, value) =
  let* name_text = json_string name in
  let* value_text = render_value value in
  Ok (name_text ^ ":" ^ value_text)

and render_entry (key, value) =
  let* key_text = render_value key in
  let* value_text = render_value value in
  Ok (key_text, value_text)

(* Metadata and the members beyond the five are carried as parsed JSON, not as
   values. Member order and number lexemes are preserved. *)
let rec render_json (node : Json_ast.t) =
  match node.Json_ast.node with
  | Json_ast.Null -> "null"
  | Json_ast.Bool true -> "true"
  | Json_ast.Bool false -> "false"
  | Json_ast.Number lexeme -> lexeme
  | Json_ast.String text -> escaped text
  | Json_ast.Array items ->
      "[" ^ String.concat "," (List.map render_json items) ^ "]"
  | Json_ast.Object members ->
      let render_member (member : Json_ast.member) =
        escaped member.Json_ast.key ^ ":" ^ render_json member.Json_ast.value
      in
      "{" ^ String.concat "," (List.map render_member members) ^ "}"

let render_named_value (name, value) =
  let* name_text = json_string name in
  let* value_text = render_value value in
  Ok (name_text ^ ":" ^ value_text)

let render_state (state : Reader.state) : (string, Value.error) result =
  let* values = joined render_named_value state.Reader.values in
  let meta =
    match state.Reader.meta with
    | None -> []
    | Some node -> [ "\"#meta\":" ^ render_json node ]
  in
  let members = meta @ if values = "" then [] else [ values ] in
  Ok ("{" ^ String.concat "," members ^ "}")

let write_trace (trace : Reader.trace) : (string, Value.error) result =
  let* vars = joined json_string trace.Reader.vars in
  let* states = joined render_state trace.Reader.states in
  let* params =
    match trace.Reader.params with
    | None -> Ok []
    | Some names ->
        let* body = joined json_string names in
        Ok [ "\"params\":[" ^ body ^ "]" ]
  in
  let meta =
    match trace.Reader.meta with
    | None -> []
    | Some node -> [ "\"#meta\":" ^ render_json node ]
  in
  let loop =
    match trace.Reader.loop with
    | None -> []
    | Some lexeme -> [ "\"loop\":" ^ lexeme ]
  in
  let extras =
    List.map
      (fun (name, node) -> escaped name ^ ":" ^ render_json node)
      trace.Reader.extras
  in
  let members =
    [ "\"vars\":[" ^ vars ^ "]"; "\"states\":[" ^ states ^ "]" ]
    @ meta @ loop @ params @ extras
  in
  Ok ("{" ^ String.concat "," members ^ "}")

let write_value = render_value
