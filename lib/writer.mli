(* Public surface of the ITF writer: canonical bytes for one value or for a
   trace the reader produced. A write refusal carries the same named kind as
   the construction refusal. Licence: AGPL-3.0-or-later; see README.md. *)

(* Writes one value in its canonical ADR-015 form. Set elements and map
   entries sort by rendered form; record fields keep insertion order; a
   variant writes tag before value. A value whose bytes would fall outside its
   form is refused, never repaired. *)
val write_value : Value.t -> (string, Value.error) result

(* Writes a trace in the contract member order vars, states, #meta, loop,
   params and then the members beyond the five. Metadata, the loop index and
   the members beyond the five are rendered as carried. *)
val write_trace : Reader.trace -> (string, Value.error) result
