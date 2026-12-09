(* Public surface of the ITF value type. The type is private: consumers
   pattern-match values but build them only through the validated functions
   below. Licence: AGPL-3.0-or-later; see README.md. *)

type t = private
  | Bool of bool
  | String of string
  | Bigint of string
  | List of t list
  | Tuple of t list
  | Set of t list
  | Map of (t * t) list
  | Record of (string * t) list
  | Variant of string * t
  | Unit
  | Unserializable of string

type error_kind =
  | Non_decimal_integer_text
  | Non_canonical_integer_text
  | Invalid_utf8
  | Map_entry_not_pair
  | Duplicate_record_field
  | Record_hash_field
  | Ambiguous_record_shape
  | Max_depth
  | Cycle

(* [text] is the offending input rendered as text; [offset] is present where
   the input supplies one. *)
type error = { kind : error_kind; text : string; offset : int option }

val kind_name : error_kind -> string
val bool : bool -> t
val string : string -> (t, error) result
val bigint_of_text : string -> (t, error) result
val list : t list -> t
val tuple : t list -> t
val set : t list -> t

(* Entries are arrays of unknown arity, as the JSON decode layer produces
   them; an entry that is not a two-element array is refused. *)
val map : t list list -> (t, error) result

(* Field order is preserved; a duplicated field name and a field name
   starting with # are refused, so no record can carry a member name that a
   trace reader would reject. A field set that another reader branch claims is
   refused as [Ambiguous_record_shape], with the field names in [text]: the
   exact tag/value pair when the tag is a string, the exact `{"tag":"UNIT"}`
   object and the s/e/c set in any order other than shape order. *)
val record : (string * t) list -> (t, error) result

(* The reader's construction path. It applies the same refusals as [record]:
   a duplicated field name, a field name starting with # and the colliding
   field sets, so every construction door into the record form enforces one
   law. [variant] and [unserializable] take their text without the UTF-8
   check, and the writer refuses text that is not valid UTF-8. Each refusal
   names its kind. *)
val record_read : (string * t) list -> (t, error) result

(* The tag is a JSON string; the payload is any value, including a variant. *)
val variant : string -> t -> t
val unit : t
val unserializable : string -> t
val is_grammar_text : string -> bool
val is_canonical_text : string -> bool
val equal : t -> t -> bool
