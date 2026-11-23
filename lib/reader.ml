(* Reader: trace structure and value decode. Licence: AGPL-3.0-or-later;
   see README.md. *)

type refusal_kind =
  | Json_syntax
  | Invalid_utf8
  | Duplicate_member
  | Trace_shape
  | State_shape
  | Vars_name
  | State_meta
  | Loop_shape
  | Params_shape
  | Param_element
  | Hash_unknown
  | Hash_multiple
  | Hash_beside_member
  | Record_hash_field
  | Ambiguous_record_shape
  | Bare_number
  | Set_shape
  | Tuple_shape
  | Map_shape
  | Unserializable_shape
  | Null_value
  | Non_decimal_integer_text
  | Non_canonical_integer_text
  | Structural_bigint_shape

type refusal = {
  kind : refusal_kind;
  path : string option;
  offset : int option;
  text : string option;
}

type state = {
  meta : Json_ast.t option;
  index : string option;
  values : (string * Value.t) list;
}

type trace = {
  vars : string list;
  states : state list;
  loop : string option;
  meta : Json_ast.t option;
  params : string list option;
  extras : (string * Json_ast.t) list;
}

let class_number (kind : refusal_kind) =
  match kind with
  | Json_syntax -> Some 1
  | Invalid_utf8 -> Some 14
  | Duplicate_member -> Some 2
  | Trace_shape -> Some 2
  | State_shape -> Some 4
  | Vars_name -> Some 15
  | State_meta -> Some 6
  | Loop_shape -> Some 7
  | Params_shape -> Some 8
  | Param_element -> Some 8
  | Hash_unknown -> Some 9
  | Hash_multiple -> Some 9
  | Hash_beside_member -> Some 9
  | Record_hash_field -> Some 9
  | Ambiguous_record_shape -> None
  | Bare_number -> Some 10
  | Set_shape -> Some 10
  | Tuple_shape -> Some 10
  | Map_shape -> Some 10
  | Unserializable_shape -> None
  | Null_value -> None
  | Non_decimal_integer_text -> None
  | Non_canonical_integer_text -> None
  | Structural_bigint_shape -> None

let kind_name (kind : refusal_kind) =
  match kind with
  | Json_syntax -> "json syntax"
  | Invalid_utf8 -> "invalid UTF-8"
  | Duplicate_member -> "duplicate member"
  | Trace_shape -> "trace shape"
  | State_shape -> "state shape"
  | Vars_name -> "vars name"
  | State_meta -> "state meta"
  | Loop_shape -> "loop shape"
  | Params_shape -> "params shape"
  | Param_element -> "params element"
  | Hash_unknown -> "unknown # constructor"
  | Hash_multiple -> "more than one # key"
  | Hash_beside_member -> "# constructor beside other members"
  | Record_hash_field -> "record field starts with #"
  | Ambiguous_record_shape -> "ambiguous record shape"
  | Bare_number -> "bare JSON number"
  | Set_shape -> "#set is not an array"
  | Tuple_shape -> "#tup is not an array"
  | Map_shape -> "#map shape"
  | Unserializable_shape -> "#unserializable value"
  | Null_value -> "null value"
  | Non_decimal_integer_text -> "non-decimal integer text"
  | Non_canonical_integer_text -> "non-canonical integer text"
  | Structural_bigint_shape -> "integer shape"

let extra_names trace = List.map fst trace.extras
let ( let* ) = Result.bind
let at (node : Json_ast.t) = Json_ast.path_to_string node.Json_ast.path
let refuse kind ?path ?offset ?text () = { kind; path; offset; text }

(* A JSON number lexeme that denotes an integer: optional minus, then zero or
   a nonzero digit run, with no fraction or exponent. *)
let is_json_integer_lexeme text =
  let length = String.length text in
  let start = if length > 0 && text.[0] = '-' then 1 else 0 in
  let is_digit character = character >= '0' && character <= '9' in
  if start >= length then false
  else if text.[start] = '0' then start + 1 = length
  else if text.[start] >= '1' && text.[start] <= '9' then
    let rec digits index =
      index >= length || (is_digit text.[index] && digits (index + 1))
    in
    digits (start + 1)
  else false

let make_trace ~vars ~states ?loop ?meta ?params ?(extras = []) () =
  match loop with
  | Some text when not (is_json_integer_lexeme text) ->
      Error (refuse Loop_shape ~path:"loop" ())
  | _ -> Ok { vars; states; loop; meta; params; extras }

let refusal_of_node kind (node : Json_ast.t) =
  refuse kind ~path:(at node) ~offset:node.Json_ast.offset ()

(* Reports the first repeated member name, at the member's own path. The parse
   pass keeps duplicates; this pass refuses them. *)
let check_duplicates (members : Json_ast.member list) : (unit, refusal) result =
  let rec scan seen = function
    | [] -> Ok ()
    | (member : Json_ast.member) :: rest ->
        if List.mem member.key seen then
          Error
            (refuse Duplicate_member ~path:(at member.value)
               ~offset:member.key_offset ~text:member.key ())
        else scan (member.key :: seen) rest
  in
  scan [] members

let is_hash_key key = String.length key > 0 && key.[0] = '#'

let is_constructor = function
  | "#bigint" | "#set" | "#tup" | "#map" | "#unserializable" -> true
  | _ -> false

(* A compact rendering of a JSON value, for a refusal that carries the raw
   value rather than a text. *)
let rec render_json (node : Json_ast.t) =
  match node.Json_ast.node with
  | Json_ast.Null -> "null"
  | Json_ast.Bool true -> "true"
  | Json_ast.Bool false -> "false"
  | Json_ast.Number lexeme -> lexeme
  | Json_ast.String text -> Printf.sprintf "%S" text
  | Json_ast.Array items ->
      "[" ^ String.concat "," (List.map render_json items) ^ "]"
  | Json_ast.Object members ->
      let render_member (member : Json_ast.member) =
        Printf.sprintf "%S:%s" member.key (render_json member.value)
      in
      "{" ^ String.concat "," (List.map render_member members) ^ "}"

let of_segments segments =
  List.fold_left
    (fun path segment -> Json_ast.Step (segment, path))
    Json_ast.Origin segments

(* Replaces the [from] prefix of [path] with [onto]. Both are parent chains;
   the segment lists are materialised only for a hash-constructor subtree. *)
let rebase_path ~from ~onto path =
  let from = Json_ast.segments from in
  let onto = Json_ast.segments onto in
  let rec loop from path =
    match (from, path) with
    | [], _ -> onto @ path
    | _ :: from_rest, segment :: path_rest when segment = List.hd from ->
        loop from_rest path_rest
    | _ -> path
  in
  of_segments (loop from (Json_ast.segments path))

(* Rebuilds a subtree under a new logical path prefix. A hash constructor's
   member value sits under the constructor key in the raw JSON, but its value
   path is the object's own path. *)
let rec rebase ~from ~onto (node : Json_ast.t) : Json_ast.t =
  let path = rebase_path ~from ~onto node.Json_ast.path in
  let node_ =
    match node.Json_ast.node with
    | Json_ast.Object members ->
        Json_ast.Object
          (List.map
             (fun (member : Json_ast.member) ->
               { member with Json_ast.value = rebase ~from ~onto member.value })
             members)
    | Json_ast.Array items ->
        Json_ast.Array (List.map (rebase ~from ~onto) items)
    | other -> other
  in
  { Json_ast.offset = node.Json_ast.offset; path; node = node_ }

let decode_bigint ~standalone ~(location : Json_ast.t) (value : Json_ast.t) =
  let offset = location.Json_ast.offset in
  match value.Json_ast.node with
  | Json_ast.String text -> (
      if not (Value.is_grammar_text text) then
        Error
          (refuse Non_decimal_integer_text ~path:(at location) ~offset ~text ())
      else if standalone && not (Value.is_canonical_text text) then
        Error
          (refuse Non_canonical_integer_text ~path:(at location) ~offset ~text
             ())
      else
        match Value.bigint_of_text text with
        | Ok value -> Ok value
        | Error _ ->
            Error
              (refuse Non_decimal_integer_text ~path:(at location) ~offset ~text
                 ()))
  | _ ->
      Error
        (refuse Non_decimal_integer_text ~path:(at location) ~offset
           ~text:(render_json value) ())

let rec decode_all (nodes : Json_ast.t list) : (Value.t list, refusal) result =
  match nodes with
  | [] -> Ok []
  | node :: rest -> (
      match decode_node node with
      | Error refusal -> Error refusal
      | Ok value -> (
          match decode_all rest with
          | Error refusal -> Error refusal
          | Ok values -> Ok (value :: values)))

and decode_node ?(shape_member = false) (node : Json_ast.t) :
    (Value.t, refusal) result =
  match node.Json_ast.node with
  | Json_ast.Null -> Error (refusal_of_node Null_value node)
  | Json_ast.Bool value -> Ok (Value.bool value)
  | Json_ast.Number _ -> Error (refusal_of_node Bare_number node)
  | Json_ast.String text -> (
      match Value.string text with
      | Ok value -> Ok value
      | Error _ ->
          Error
            (refuse Invalid_utf8 ~path:(at node) ~offset:node.Json_ast.offset ())
      )
  | Json_ast.Array items -> (
      match decode_all items with
      | Error refusal -> Error refusal
      | Ok values -> Ok (Value.list values))
  | Json_ast.Object members -> decode_object ~shape_member node members

and decode_object ~shape_member (node : Json_ast.t) members =
  match check_duplicates members with
  | Error refusal -> Error refusal
  | Ok () -> (
      let hash_keys =
        List.filter
          (fun (member : Json_ast.member) -> is_hash_key member.key)
          members
      in
      match hash_keys with
      | [] -> decode_plain node members
      | [ member ] ->
          if not (is_constructor member.key) then
            if List.length members > 1 then
              Error (refusal_of_node Record_hash_field node)
            else Error (refusal_of_node Hash_unknown node)
          else if List.length members > 1 then
            Error (refusal_of_node Hash_beside_member node)
          else decode_hashed ~shape_member node member
      | _ -> Error (refusal_of_node Hash_multiple node))

and decode_hashed ~shape_member node (member : Json_ast.member) =
  let value = member.value in
  match member.key with
  | "#bigint" ->
      decode_bigint ~standalone:(not shape_member) ~location:node value
  | "#set" | "#tup" -> (
      match value.Json_ast.node with
      | Json_ast.Array _ -> (
          let value =
            rebase ~from:value.Json_ast.path ~onto:node.Json_ast.path value
          in
          match value.Json_ast.node with
          | Json_ast.Array items -> (
              match decode_all items with
              | Error refusal -> Error refusal
              | Ok values ->
                  Ok
                    (if member.key = "#set" then Value.set values
                     else Value.tuple values))
          | _ -> assert false)
      | _ ->
          Error
            (refusal_of_node
               (if member.key = "#set" then Set_shape else Tuple_shape)
               node))
  | "#map" -> (
      match value.Json_ast.node with
      | Json_ast.Array _ -> (
          let value =
            rebase ~from:value.Json_ast.path ~onto:node.Json_ast.path value
          in
          match value.Json_ast.node with
          | Json_ast.Array entries -> (
              match decode_entries entries with
              | Error refusal -> Error refusal
              | Ok pairs -> (
                  match Value.map (List.map (fun (k, v) -> [ k; v ]) pairs) with
                  | Ok value -> Ok value
                  | Error _ -> Error (refusal_of_node Map_shape node)))
          | _ -> assert false)
      | _ -> Error (refusal_of_node Map_shape node))
  | "#unserializable" -> (
      match value.Json_ast.node with
      | Json_ast.String text -> Ok (Value.unserializable text)
      | _ -> Error (refusal_of_node Unserializable_shape node))
  | _ -> Error (refusal_of_node Hash_unknown node)

and decode_entries (entries : Json_ast.t list) :
    ((Value.t * Value.t) list, refusal) result =
  match entries with
  | [] -> Ok []
  | entry :: rest -> (
      match entry.Json_ast.node with
      | Json_ast.Array [ key; value ] -> (
          match (decode_node key, decode_node value) with
          | Ok key, Ok value -> (
              match decode_entries rest with
              | Error refusal -> Error refusal
              | Ok pairs -> Ok ((key, value) :: pairs))
          | Error refusal, _ | _, Error refusal -> Error refusal)
      | _ -> Error (refusal_of_node Map_shape entry))

and decode_plain node members =
  let members_of =
    List.map
      (fun (member : Json_ast.member) -> (member.key, member.value))
      members
  in
  let names = List.map fst members_of in
  if List.length members = 2 && List.mem "tag" names && List.mem "value" names
  then
    match List.assoc "tag" members_of with
    | { Json_ast.node = Json_ast.String tag; _ } -> (
        match decode_node (List.assoc "value" members_of) with
        | Error refusal -> Error refusal
        | Ok payload -> Ok (Value.variant tag payload))
    | _ -> decode_record node members
  else
    match members with
    | [ member ]
      when member.key = "tag"
           &&
           match member.value.Json_ast.node with
           | Json_ast.String "UNIT" -> true
           | _ -> false ->
        Ok Value.unit
    | _ ->
        if
          List.length members = 3
          && List.mem "s" names && List.mem "e" names && List.mem "c" names
        then decode_shape node members
        else decode_record node members

and decode_record node (members : Json_ast.member list) =
  let rec collect acc = function
    | [] -> Ok (List.rev acc)
    | (member : Json_ast.member) :: rest -> (
        match decode_node member.value with
        | Error refusal -> Error refusal
        | Ok value -> collect ((member.key, value) :: acc) rest)
  in
  match collect [] members with
  | Error refusal -> Error refusal
  | Ok fields -> (
      match Value.record_read fields with
      | Ok value -> Ok value
      | Error error ->
          let kind =
            (* record_read refuses only these three kinds. *)
            match error.Value.kind with
            | Value.Duplicate_record_field -> Duplicate_member
            | Value.Record_hash_field -> Record_hash_field
            | Value.Ambiguous_record_shape -> Ambiguous_record_shape
            | _ -> assert false
          in
          Error (refusal_of_node kind node))

and decode_shape node members =
  let find key =
    List.find (fun (member : Json_ast.member) -> member.key = key) members
  in
  let member key = (find key).value in
  let shape_member value =
    match decode_node ~shape_member:true value with
    | Error refusal -> Error refusal
    | Ok (Value.Bigint _ as value) -> Ok value
    | Ok _ -> Error (refusal_of_node Structural_bigint_shape value)
  in
  let shape_chunks value =
    match value.Json_ast.node with
    | Json_ast.Array items -> (
        match decode_shape_chunks [] items with
        | Error refusal -> Error refusal
        | Ok chunks -> Ok (Value.list chunks))
    | _ -> (
        match decode_node ~shape_member:true value with
        | Error refusal -> Error refusal
        | Ok _ -> Error (refusal_of_node Structural_bigint_shape value))
  in
  match (shape_member (member "s"), shape_member (member "e")) with
  | Error refusal, _ | _, Error refusal -> Error refusal
  | Ok s, Ok e -> (
      match shape_chunks (member "c") with
      | Error refusal -> Error refusal
      | Ok c -> (
          match Value.record [ ("s", s); ("e", e); ("c", c) ] with
          | Ok value -> Ok value
          | Error _ -> Error (refusal_of_node Duplicate_member node)))

and decode_shape_chunks acc (items : Json_ast.t list) =
  match items with
  | [] -> Ok (List.rev acc)
  | item :: rest -> (
      match decode_node ~shape_member:true item with
      | Error refusal -> Error refusal
      | Ok (Value.Bigint _ as value) -> decode_shape_chunks (value :: acc) rest
      | Ok _ -> Error (refusal_of_node Structural_bigint_shape item))

let decode_value node = decode_node node

let is_integer_lexeme text =
  not
    (String.contains text '.' || String.contains text 'e'
   || String.contains text 'E')

let member_opt key (members : Json_ast.member list) =
  List.find_opt (fun (member : Json_ast.member) -> member.key = key) members

let decode_vars (members : Json_ast.member list) =
  match member_opt "vars" members with
  | None -> Error (refuse Trace_shape ~path:"vars" ())
  | Some { Json_ast.value; _ } -> (
      match value.Json_ast.node with
      | Json_ast.Array items -> (
          let rec collect acc = function
            | [] -> Ok (List.rev acc)
            | (item : Json_ast.t) :: rest -> (
                match item.Json_ast.node with
                | Json_ast.String name -> collect (name :: acc) rest
                | _ -> Error (refusal_of_node Trace_shape item))
          in
          match collect [] items with
          | Error refusal -> Error refusal
          | Ok [] ->
              Error
                (refuse Vars_name ~path:"vars" ~offset:value.Json_ast.offset ())
          | Ok names -> (
              let rec find_empty index = function
                | [] -> None
                | (item : Json_ast.t) :: rest -> (
                    match item.Json_ast.node with
                    | Json_ast.String "" -> Some (index, item.Json_ast.offset)
                    | _ -> find_empty (index + 1) rest)
              in
              match find_empty 0 items with
              | None -> Ok names
              | Some (index, offset) ->
                  Error
                    (refuse Vars_name ~path:(Printf.sprintf "vars/%d" index)
                       ~offset ())
              ))
      | _ -> Error (refusal_of_node Trace_shape value))

type raw_state = {
  raw_meta : Json_ast.t option;
  raw_index : string option;
  raw_members : Json_ast.member list;
}

let decode_state (members : Json_ast.member list) =
  match check_duplicates members with
  | Error refusal -> Error refusal
  | Ok () -> (
      match member_opt "#meta" members with
      | None -> Ok { raw_meta = None; raw_index = None; raw_members = members }
      | Some { Json_ast.value; _ } -> (
          match value.Json_ast.node with
          | Json_ast.Object meta_members -> (
              match check_duplicates meta_members with
              | Error refusal -> Error refusal
              | Ok () -> (
                  match member_opt "index" meta_members with
                  | None ->
                      Ok
                        {
                          raw_meta = Some value;
                          raw_index = None;
                          raw_members = members;
                        }
                  | Some { Json_ast.value = index; _ } -> (
                      match index.Json_ast.node with
                      | Json_ast.Number lexeme when is_integer_lexeme lexeme ->
                          Ok
                            {
                              raw_meta = Some value;
                              raw_index = Some lexeme;
                              raw_members = members;
                            }
                      | _ -> Error (refusal_of_node State_meta index))))
          | _ -> Error (refusal_of_node State_meta value)))

let decode_state_containers (members : Json_ast.member list) =
  match member_opt "states" members with
  | None -> Error (refuse Trace_shape ~path:"states" ())
  | Some { Json_ast.value; _ } -> (
      match value.Json_ast.node with
      | Json_ast.Array items ->
          let rec loop acc = function
            | [] -> Ok (List.rev acc)
            | (item : Json_ast.t) :: rest -> (
                match item.Json_ast.node with
                | Json_ast.Object state_members ->
                    loop ((item, state_members) :: acc) rest
                | _ -> Error (refusal_of_node State_shape item))
          in
          loop [] items
      | _ -> Error (refusal_of_node Trace_shape value))

let decode_state_metas (containers : (Json_ast.t * Json_ast.member list) list) =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | (_, state_members) :: rest -> (
        match decode_state state_members with
        | Error refusal -> Error refusal
        | Ok state -> loop (state :: acc) rest)
  in
  loop [] containers

let decode_meta (members : Json_ast.member list) =
  match member_opt "#meta" members with
  | None -> Ok None
  | Some { Json_ast.value; _ } -> (
      match value.Json_ast.node with
      | Json_ast.Object meta_members -> (
          match check_duplicates meta_members with
          | Error refusal -> Error refusal
          | Ok () -> Ok (Some value))
      | _ -> Error (refusal_of_node Trace_shape value))

let decode_loop (members : Json_ast.member list) =
  match member_opt "loop" members with
  | None -> Ok None
  | Some { Json_ast.value; _ } -> (
      match value.Json_ast.node with
      | Json_ast.Number lexeme when is_integer_lexeme lexeme -> Ok (Some lexeme)
      | _ -> Error (refusal_of_node Loop_shape value))

let decode_params (members : Json_ast.member list) =
  match member_opt "params" members with
  | None -> Ok None
  | Some { Json_ast.value; _ } -> (
      match value.Json_ast.node with
      | Json_ast.Array items -> (
          let rec collect acc = function
            | [] -> Ok (List.rev acc)
            | (item : Json_ast.t) :: rest -> (
                match item.Json_ast.node with
                | Json_ast.String name -> collect (name :: acc) rest
                | _ -> Error (refusal_of_node Param_element item))
          in
          match collect [] items with
          | Error refusal -> Error refusal
          | Ok names -> Ok (Some names))
      | _ -> Error (refusal_of_node Params_shape value))

let known_member = function
  | "vars" | "states" | "#meta" | "loop" | "params" -> true
  | _ -> false

let decode_state_values (raw : raw_state) =
  let rec loop acc = function
    | [] -> Ok (List.rev acc)
    | (member : Json_ast.member) :: rest -> (
        if member.key = "#meta" then loop acc rest
        else
          match decode_node member.value with
          | Error refusal -> Error refusal
          | Ok value -> loop ((member.key, value) :: acc) rest)
  in
  match loop [] raw.raw_members with
  | Error refusal -> Error refusal
  | Ok values -> Ok { meta = raw.raw_meta; index = raw.raw_index; values }

let rec decode_state_values_all (raw_states : raw_state list) =
  match raw_states with
  | [] -> Ok []
  | raw :: rest -> (
      match decode_state_values raw with
      | Error refusal -> Error refusal
      | Ok state -> (
          match decode_state_values_all rest with
          | Error refusal -> Error refusal
          | Ok states -> Ok (state :: states)))

let decode_trace (node : Json_ast.t) : (trace, refusal) result =
  match node.Json_ast.node with
  | Json_ast.Object members -> (
      match check_duplicates members with
      | Error refusal -> Error refusal
      | Ok () ->
          let* vars = decode_vars members in
          let* containers = decode_state_containers members in
          let* meta = decode_meta members in
          let* raw_states = decode_state_metas containers in
          let* loop = decode_loop members in
          let* params = decode_params members in
          let extras =
            List.filter_map
              (fun (member : Json_ast.member) ->
                if known_member member.key then None
                else Some (member.key, member.value))
              members
          in
          let* states = decode_state_values_all raw_states in
          make_trace ~vars ~states ?loop ?meta ?params ~extras ())
  | _ -> Error (refusal_of_node Trace_shape node)

let of_json_error (error : Json.error) =
  let kind =
    match error.Json.kind with
    | Json.Invalid_utf8 -> Invalid_utf8
    | _ -> Json_syntax
  in
  {
    kind;
    path = None;
    offset = Some error.Json.offset;
    text = Some error.Json.message;
  }

type visit = { count : int; path : string; offset : int }
type decision = Continue | Stop

type outcome =
  | Completed of trace
  | Stopped of visit
  | Refused of refusal

(* One pre-order walk over the parsed tree. The callback is consulted before
   a node's children are descended into, and the first Stop ends the walk. *)
let rec walk_budget budget count (node : Json_ast.t) =
  let visit =
    {
      count;
      path = Json_ast.path_to_string node.Json_ast.path;
      offset = node.Json_ast.offset;
    }
  in
  match budget visit with
  | Stop -> (count, Some visit)
  | Continue -> (
      let next = count + 1 in
      match node.Json_ast.node with
      | Json_ast.Object members ->
          let rec loop count = function
            | [] -> (count, None)
            | (member : Json_ast.member) :: rest -> (
                let count, stopped = walk_budget budget count member.value in
                match stopped with
                | Some _ -> (count, stopped)
                | None -> loop count rest)
          in
          loop next members
      | Json_ast.Array items ->
          let rec loop count = function
            | [] -> (count, None)
            | item :: rest -> (
                let count, stopped = walk_budget budget count item in
                match stopped with
                | Some _ -> (count, stopped)
                | None -> loop count rest)
          in
          loop next items
      | _ -> (next, None))

let read ?budget input =
  match Json.parse input with
  | Error error -> Refused (of_json_error error)
  | Ok tree -> (
      let stopped =
        match budget with
        | None -> None
        | Some budget ->
            let _, stopped = walk_budget budget 1 tree in
            stopped
      in
      match stopped with
      | Some visit -> Stopped visit
      | None -> (
          match decode_trace tree with
          | Ok trace -> Completed trace
          | Error refusal -> Refused refusal))
