(* Public surface of the ITF reader: a trace-structure pass over a parsed
   JSON tree and a value-decode pass that runs on any parsed subtree.
   Licence: AGPL-3.0-or-later; see README.md. *)

(* One named refusal per rule the reader enforces. The names follow the
   integer-text, value-form and trace-shape rules. *)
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
  | Max_depth
  | Cycle

(* [kind] names the rule; [path] is the JSON path where one exists and is
   absent only for a refusal raised before the tree is parsed; [offset] is
   the byte offset the parser supplied; [text] is the raw input where the
   integer-text rule requires it. *)
type refusal = {
  kind : refusal_kind;
  path : string option;
  offset : int option;
  text : string option;
}

(* The refusal class the classed rules report. The integer-text, null,
   structural and ambiguous-record-shape refusals carry no class: the consumer
   assigns those. *)
val class_number : refusal_kind -> int option
val kind_name : refusal_kind -> string

(* One state: its metadata object as data, its index as decimal text when
   present and every state variable value in input order. *)
type state = {
  meta : Json_ast.t option;
  index : string option;
  values : (string * Value.t) list;
}

(* A trace: the declared variable names, the states, the loop index as
   decimal text when present, the metadata object as data, the parameters as
   data when the member is present and the members beyond those five,
   carried unread. A trace is built only through [make_trace] or by reading,
   so a trace outside the constructor's contract cannot exist. *)
type trace = private {
  vars : string list;
  states : state list;
  loop : string option;
  meta : Json_ast.t option;
  params : string list option;
  extras : (string * Json_ast.t) list;
}

(* Build a trace. A [loop] text outside the canonical decimal grammar is
   refused: a text outside the [-][0-9]+ grammar is [Non_decimal_integer_text],
   and a grammar-valid non-canonical text is [Non_canonical_integer_text], both
   at path [loop]. An extras member name must be valid UTF-8, outside the five
   reserved trace member names and distinct from the other extras names. A name
   that breaks the rule is refused as [Invalid_utf8] or [Trace_shape], because
   the writer would emit a document the reader refuses. *)
val make_trace :
  vars:string list ->
  states:state list ->
  ?loop:string ->
  ?meta:Json_ast.t ->
  ?params:string list ->
  ?extras:(string * Json_ast.t) list ->
  unit ->
  (trace, refusal) result

(* The names of the members carried beyond the five. *)
val extra_names : trace -> string list

(* A node as the budget callback sees it: its one-based position in the
   document-order walk, its JSON path and its byte offset. *)
type visit = Json.visit = { count : int; path : string; offset : int }

(* The callback's answer: continue the read, or stop it. *)
type decision = Json.decision = Continue | Stop

(* A read's named outcome. A stop is a sibling of completion and refusal,
   not an error and not an exception. *)
type ('a, 'e) outcome = ('a, 'e) Json.outcome =
  | Completed of 'a
  | Stopped of visit
  | Refused of 'e

(* Decode one parsed value node. The node may be a subtree of a larger
   tree; its path is the one the parser recorded. [max_depth] bounds the
   nesting, [Some 1024] by default; [None] removes the bound. A repeated
   node on the current path is refused as [Cycle]. *)
val decode_value :
  ?max_depth:int option ->
  ?budget:(visit -> decision) ->
  Json_ast.t ->
  (Value.t, refusal) outcome

(* Decode one parsed trace and every state variable value under it.
   [max_depth] has the same meaning and default as [decode_value]. The optional
   [budget] callback walks the subtree once before the decode; its first
   [Stop] returns a [Stopped] outcome and no trace is decoded. *)
val decode_trace :
  ?max_depth:int option ->
  ?budget:(visit -> decision) ->
  Json_ast.t ->
  (trace, refusal) outcome

(* Parse and decode a trace held as UTF-8 bytes. With no [budget] the read
   runs to completion. With one, the parsed tree is walked once in document
   order, the callback is consulted before a node's children are descended
   into, and the first [Stop] ends the read with [Stopped] carrying that
   node's count, path and offset. The walk precedes the decode pass, so a
   stop reports no refusal. The parse and the decode both bound nesting at
   1024 nodes by default; [max_depth] replaces the bound, and [None] removes
   it. The budget callback still runs and still stops the walk when the bound
   is removed, so the two controls are independent. *)
val read :
  ?max_depth:int option ->
  ?budget:(visit -> decision) ->
  string ->
  (trace, refusal) outcome
