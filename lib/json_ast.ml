(* JSON document tree. Object members keep their input order and duplicate
   names, and every node records its byte offset and a parent-chain path. The
   chain costs one allocation per node; the slash rendering is built only when
   a diagnostic needs it. Licence: AGPL-3.0-or-later; see README.md. *)

type segment = Key of string | Index of int

(* A node's path as a parent chain: [Step (segment, parent)] carries the node's
   own segment and the chain to its parent, so a child path costs one cons
   rather than a copy of every ancestor segment. *)
type path = Origin | Step of segment * path

type t = { offset : int; path : path; node : node }

and node =
  | Null
  | Bool of bool
  | Number of string
  | String of string
  | Array of t list
  | Object of member list

and member = { key : string; key_offset : int; value : t }

let child path segment = Step (segment, path)

(* The ancestor segments in document order, materialised on demand. *)
let segments path =
  let rec walk acc = function
    | Origin -> acc
    | Step (segment, parent) -> walk (segment :: acc) parent
  in
  walk [] path

let path_to_string (path : path) : string =
  let segment = function Key key -> key | Index index -> string_of_int index in
  String.concat "/" (List.map segment (segments path))
