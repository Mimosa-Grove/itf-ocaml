(* JSON parser: byte-level UTF-8 validation, byte-offset diagnostics, verbatim
   number lexemes, ordered object members with duplicate names retained.
   Licence: AGPL-3.0-or-later; see README.md. *)

type error_kind =
  | Invalid_utf8
  | Truncated_input
  | Invalid_token
  | Invalid_escape
  | Control_character
  | Invalid_number
  | Trailing_data
  | Empty_document

type error = { kind : error_kind; offset : int; message : string }

exception Refusal of error_kind * int * string
exception Truncated

let is_whitespace = function
  | ' ' | '\t' | '\n' | '\r' -> true
  | _ -> false

let is_digit character = character >= '0' && character <= '9'

let is_hex = function
  | '0' .. '9' | 'a' .. 'f' | 'A' .. 'F' -> true
  | _ -> false

let hex_value = function
  | '0' .. '9' as character -> Char.code character - Char.code '0'
  | 'a' .. 'f' as character -> Char.code character - Char.code 'a' + 10
  | 'A' .. 'F' as character -> Char.code character - Char.code 'A' + 10
  | _ -> 0

let add_utf8 (buffer : Buffer.t) (code_point : int) =
  if code_point < 0x80 then Buffer.add_char buffer (Char.chr code_point)
  else if code_point < 0x800 then begin
    Buffer.add_char buffer (Char.chr (0xC0 lor (code_point lsr 6)));
    Buffer.add_char buffer (Char.chr (0x80 lor (code_point land 0x3F)))
  end
  else if code_point < 0x10000 then begin
    Buffer.add_char buffer (Char.chr (0xE0 lor (code_point lsr 12)));
    Buffer.add_char buffer (Char.chr (0x80 lor ((code_point lsr 6) land 0x3F)));
    Buffer.add_char buffer (Char.chr (0x80 lor (code_point land 0x3F)))
  end
  else begin
    Buffer.add_char buffer (Char.chr (0xF0 lor (code_point lsr 18)));
    Buffer.add_char buffer (Char.chr (0x80 lor ((code_point lsr 12) land 0x3F)));
    Buffer.add_char buffer (Char.chr (0x80 lor ((code_point lsr 6) land 0x3F)));
    Buffer.add_char buffer (Char.chr (0x80 lor (code_point land 0x3F)))
  end

let parse (input : string) : (Json_ast.t, error) result =
  match Utf8.first_invalid input with
  | Some offset ->
    Error { kind = Invalid_utf8; offset; message = "invalid UTF-8" }
  | None ->
    let length = String.length input in
    let position = ref 0 in
    let skip_whitespace () =
      while !position < length && is_whitespace input.[!position] do
        incr position
      done
    in
    let need_character () = if !position >= length then raise Truncated in
    let refuse kind offset message = raise (Refusal (kind, offset, message)) in
    let hex4 () =
      if !position + 4 > length then raise Truncated;
      let value = ref 0 in
      for offset = 0 to 3 do
        let character = input.[!position + offset] in
        if not (is_hex character) then
          refuse Invalid_escape (!position + offset)
            "invalid hexadecimal escape";
        value := (!value lsl 4) lor hex_value character
      done;
      position := !position + 4;
      !value
    in
    let parse_string () =
      incr position;
      let buffer = Buffer.create 16 in
      let rec loop () =
        need_character ();
        let character = input.[!position] in
        if character = '"' then begin
          incr position;
          Buffer.contents buffer
        end
        else if character = '\\' then begin
          let escape_offset = !position in
          incr position;
          need_character ();
          let escape = input.[!position] in
          incr position;
          match escape with
          | '"' -> Buffer.add_char buffer '"'; loop ()
          | '\\' -> Buffer.add_char buffer '\\'; loop ()
          | '/' -> Buffer.add_char buffer '/'; loop ()
          | 'b' -> Buffer.add_char buffer '\b'; loop ()
          | 'f' -> Buffer.add_char buffer '\012'; loop ()
          | 'n' -> Buffer.add_char buffer '\n'; loop ()
          | 'r' -> Buffer.add_char buffer '\r'; loop ()
          | 't' -> Buffer.add_char buffer '\t'; loop ()
          | 'u' ->
            let high = hex4 () in
            if high >= 0xD800 && high <= 0xDBFF then begin
              if !position + 1 >= length then raise Truncated;
              if input.[!position] <> '\\' || input.[!position + 1] <> 'u' then
                refuse Invalid_escape escape_offset "unpaired high surrogate";
              position := !position + 2;
              let low = hex4 () in
              if low < 0xDC00 || low > 0xDFFF then
                refuse Invalid_escape escape_offset "invalid low surrogate";
              add_utf8 buffer
                (0x10000 + ((high - 0xD800) lsl 10) + (low - 0xDC00));
              loop ()
            end
            else if high >= 0xDC00 && high <= 0xDFFF then
              refuse Invalid_escape escape_offset "unpaired low surrogate"
            else begin
              add_utf8 buffer high;
              loop ()
            end
          | _ -> refuse Invalid_escape escape_offset "invalid escape"
        end
        else if Char.code character < 0x20 then
          refuse Control_character !position "control character in string"
        else begin
          Buffer.add_char buffer character;
          incr position;
          loop ()
        end
      in
      loop ()
    in
    let parse_number () =
      let start = !position in
      if input.[!position] = '-' then incr position;
      need_character ();
      if input.[!position] = '0' then incr position
      else if input.[!position] >= '1' && input.[!position] <= '9' then
        while !position < length && is_digit input.[!position] do
          incr position
        done
      else refuse Invalid_number start "malformed number";
      if !position < length && input.[!position] = '.' then begin
        incr position;
        need_character ();
        if not (is_digit input.[!position]) then
          refuse Invalid_number start "malformed number";
        while !position < length && is_digit input.[!position] do
          incr position
        done
      end;
      if !position < length && (input.[!position] = 'e' || input.[!position] = 'E')
      then begin
        incr position;
        if !position < length && (input.[!position] = '+' || input.[!position] = '-')
        then incr position;
        need_character ();
        if not (is_digit input.[!position]) then
          refuse Invalid_number start "malformed number";
        while !position < length && is_digit input.[!position] do
          incr position
        done
      end;
      String.sub input start (!position - start)
    in
    let rec parse_value (path : Json_ast.path) : Json_ast.t =
      skip_whitespace ();
      need_character ();
      let offset = !position in
      match input.[!position] with
      | '{' -> parse_object offset path
      | '[' -> parse_array offset path
      | '"' ->
        let value = parse_string () in
        { Json_ast.offset = offset; Json_ast.path = path;
          Json_ast.node = Json_ast.String value }
      | 't' ->
        parse_literal "true" (Json_ast.Bool true) offset path
      | 'f' ->
        parse_literal "false" (Json_ast.Bool false) offset path
      | 'n' -> parse_literal "null" Json_ast.Null offset path
      | '-' | '0' .. '9' ->
        let lexeme = parse_number () in
        { Json_ast.offset = offset; Json_ast.path = path;
          Json_ast.node = Json_ast.Number lexeme }
      | character ->
        refuse Invalid_token offset
          (Printf.sprintf "unexpected character %C" character)
    and parse_literal word node (offset : int) (path : Json_ast.path) :
        Json_ast.t =
      let start = !position in
      let word_length = String.length word in
      if start + word_length > length then raise Truncated;
      if String.sub input start word_length <> word then
        refuse Invalid_token start "invalid literal";
      position := start + word_length;
      { Json_ast.offset = offset; Json_ast.path = path; Json_ast.node }
    and parse_object (offset : int) (path : Json_ast.path) : Json_ast.t =
      incr position;
      skip_whitespace ();
      need_character ();
      if input.[!position] = '}' then begin
        incr position;
        { Json_ast.offset = offset; Json_ast.path = path;
          Json_ast.node = Json_ast.Object [] }
      end
      else begin
        let members = ref [] in
        let rec loop () =
          skip_whitespace ();
          need_character ();
          if input.[!position] <> '"' then
            refuse Invalid_token !position "expected object member name";
          let key_offset = !position in
          let key = parse_string () in
          skip_whitespace ();
          need_character ();
          if input.[!position] <> ':' then
            refuse Invalid_token !position "expected ':'";
          incr position;
          let value = parse_value (Json_ast.child path (Json_ast.Key key)) in
          members := { Json_ast.key = key; key_offset; value } :: !members;
          skip_whitespace ();
          need_character ();
          match input.[!position] with
          | ',' ->
            incr position;
            loop ()
          | '}' ->
            incr position;
            { Json_ast.offset = offset; Json_ast.path = path;
              Json_ast.node = Json_ast.Object (List.rev !members) }
          | _ -> refuse Invalid_token !position "expected ',' or '}'"
        in
        loop ()
      end
    and parse_array (offset : int) (path : Json_ast.path) : Json_ast.t =
      incr position;
      skip_whitespace ();
      need_character ();
      if input.[!position] = ']' then begin
        incr position;
        { Json_ast.offset = offset; Json_ast.path = path;
          Json_ast.node = Json_ast.Array [] }
      end
      else begin
        let items = ref [] in
        let index = ref 0 in
        let rec loop () =
          let value =
            parse_value (Json_ast.child path (Json_ast.Index !index))
          in
          items := value :: !items;
          incr index;
          skip_whitespace ();
          need_character ();
          match input.[!position] with
          | ',' ->
            incr position;
            loop ()
          | ']' ->
            incr position;
            { Json_ast.offset = offset; Json_ast.path = path;
              Json_ast.node = Json_ast.Array (List.rev !items) }
          | _ -> refuse Invalid_token !position "expected ',' or ']'"
        in
        loop ()
      end
    in
    try
      skip_whitespace ();
      if !position >= length then
        Error { kind = Empty_document; offset = length; message = "empty document" }
      else
        let tree = parse_value Json_ast.Origin in
        skip_whitespace ();
        if !position < length then
          Error
            {
              kind = Trailing_data;
              offset = !position;
              message = "trailing data";
            }
        else Ok tree
    with
    | Truncated ->
      Error
        {
          kind = Truncated_input;
          offset = length;
          message = "unexpected end of input";
        }
    | Refusal (kind, offset, message) -> Error { kind; offset; message }
