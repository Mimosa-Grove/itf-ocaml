(* The ITF value type: ADR-015's eleven forms with no null form. Integers
   stay decimal text and never convert. Construction goes through the
   validated functions below; the type is private so no malformed value can
   be built by hand. Licence: AGPL-3.0-or-later; see README.md. *)

type t =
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

(* [text] is the offending input rendered as text: the integer text, the
   rejected string, the duplicated field name or the arity of a map entry
   that is not a pair. [offset] is present where the input supplies one. *)
type error = { kind : error_kind; text : string; offset : int option }

let kind_name = function
  | Non_decimal_integer_text -> "non-decimal integer text"
  | Non_canonical_integer_text -> "non-canonical integer text"
  | Invalid_utf8 -> "invalid UTF-8"
  | Map_entry_not_pair -> "map entry is not a pair"
  | Duplicate_record_field -> "duplicate record field"
  | Record_hash_field -> "record field starts with #"
  | Ambiguous_record_shape -> "ambiguous record shape"
  | Max_depth -> "max-depth"
  | Cycle -> "cycle"

let is_digit byte = byte >= '0' && byte <= '9'

(* ADR-015's [-][0-9]+ grammar, read as bytes. *)
let is_grammar_text text =
  let length = String.length text in
  let start = if length > 0 && text.[0] = '-' then 1 else 0 in
  let rec digits index =
    index >= length || (is_digit text.[index] && digits (index + 1))
  in
  length > start && digits start

(* Canonical text: grammar, no leading zero except the single digit 0 and no
   negative zero. The test is textual; no integer value is built. *)
let is_canonical_text text =
  if not (is_grammar_text text) then false
  else
    let negative = text.[0] = '-' in
    let start = if negative then 1 else 0 in
    let count = String.length text - start in
    let single_zero = count = 1 && text.[start] = '0' in
    (count = 1 || text.[start] <> '0') && not (negative && single_zero)

let bool value = Bool value

let string text =
  match Utf8.first_invalid text with
  | None -> Ok (String text)
  | Some offset -> Error { kind = Invalid_utf8; text; offset = Some offset }

let bigint_of_text text =
  if is_grammar_text text then Ok (Bigint text)
  else Error { kind = Non_decimal_integer_text; text; offset = None }

let list values = List values
let tuple values = Tuple values
let set values = Set values

(* Entries arrive as arrays of unknown arity from the decode layer, so the
   pair shape is checked here rather than by the caller's type. *)
let map entries =
  let rec collect acc = function
    | [] -> Ok (Map (List.rev acc))
    | [ key; value ] :: rest -> collect ((key, value) :: acc) rest
    | entry :: _ ->
        Error
          {
            kind = Map_entry_not_pair;
            text = string_of_int (List.length entry);
            offset = None;
          }
  in
  collect [] entries

(* A field set that another reader branch claims cannot round-trip as a
   record. The exact two-key tag/value set collides only when the tag is a
   string, because a non-string tag stays a record under C4. The one-key tag
   set collides only through the exact unit object, whose value is the string
   UNIT: any other one-member tag object stays a record (specs/value_forms.qnt
   line 218 and specs/boundary.qnt lines 458 to 464). The three shape names in
   any other order read back in shape order. *)
let colliding_field_set fields =
  match fields with
  | [ ("tag", String "UNIT") ] -> true
  | [ ("tag", value); ("value", _) ] | [ ("value", _); ("tag", value) ] -> (
      match value with String _ -> true | _ -> false)
  | [ ("s", _); ("e", _); ("c", _) ] -> false
  | [ _; _; _ ] ->
      List.sort String.compare (List.map fst fields) = [ "c"; "e"; "s" ]
  | _ -> false

let record fields =
  let hash_field name = String.length name > 0 && name.[0] = '#' in
  let duplicate name =
    Error { kind = Duplicate_record_field; text = name; offset = None }
  in
  let hash_refusal name =
    Error { kind = Record_hash_field; text = name; offset = None }
  in
  (* Small records scan a list; a wide record keeps a hashtable so the scan
     stays linear. Both report the first offending field in insertion order. *)
  let rec collect_list seen = function
    | [] -> Ok ()
    | (name, _) :: rest ->
        if hash_field name then hash_refusal name
        else if List.mem name seen then duplicate name
        else collect_list (name :: seen) rest
  in
  let rec collect_table seen = function
    | [] -> Ok ()
    | (name, _) :: rest ->
        if hash_field name then hash_refusal name
        else if Hashtbl.mem seen name then duplicate name
        else (
          Hashtbl.add seen name ();
          collect_table seen rest)
  in
  match
    if List.length fields <= 8 then collect_list [] fields
    else collect_table (Hashtbl.create (List.length fields)) fields
  with
  | Error _ as error -> error
  | Ok () ->
      if colliding_field_set fields then
        Error
          {
            kind = Ambiguous_record_shape;
            text = String.concat "," (List.map fst fields);
            offset = None;
          }
      else Ok (Record fields)

(* The decode pass builds a record from the wire through the same validated
   constructor as every other caller. A wire object that collides with another
   form is refused here; the reader reports the refusal at the object path. *)
let record_read = record
let variant tag value = Variant (tag, value)
let unit = Unit
let unserializable text = Unserializable text

(* Structural equality per form: records compare field by field in order,
   sets and maps compare as multisets, variants compare tag and payload. *)
let rec equal left right =
  match (left, right) with
  | Bool a, Bool b -> a = b
  | String a, String b -> String.equal a b
  | Bigint a, Bigint b -> String.equal a b
  | List a, List b | Tuple a, Tuple b -> equal_in_order a b
  | Set a, Set b -> equal_multiset equal a b
  | Map a, Map b ->
      equal_multiset
        (fun (key, value) (other_key, other_value) ->
          equal key other_key && equal value other_value)
        a b
  | Record a, Record b -> equal_fields a b
  | Variant (tag_a, value_a), Variant (tag_b, value_b) ->
      String.equal tag_a tag_b && equal value_a value_b
  | Unit, Unit -> true
  | Unserializable a, Unserializable b -> String.equal a b
  | _ -> false

and equal_in_order left right =
  List.length left = List.length right && List.for_all2 equal left right

(* One matching element is consumed per element, so a repeated element counts:
   the construction order is not part of the value, the multiplicity is. *)
and equal_multiset : 'a. ('a -> 'a -> bool) -> 'a list -> 'a list -> bool =
 fun matches left right ->
  match left with
  | [] -> right = []
  | value :: rest -> (
      let rec take acc = function
        | [] -> None
        | other :: tail when matches value other ->
            Some (List.rev_append acc tail)
        | other :: tail -> take (other :: acc) tail
      in
      match take [] right with
      | Some remaining -> equal_multiset matches rest remaining
      | None -> false)

and equal_fields left right =
  List.length left = List.length right
  && List.for_all2
       (fun (name, value) (other_name, other_value) ->
         String.equal name other_name && equal value other_value)
       left right
