(* Public surface of the ITF writer: canonical bytes for one value or for a
   trace the reader produced. A write refusal carries the same named kind as
   the construction refusal. Licence: AGPL-3.0-or-later; see README.md. *)

(* Writes one value in its canonical ADR-015 form. Set elements and map
   entries sort by rendered form; record fields keep insertion order; a
   variant writes tag before value. A value whose bytes would fall outside its
   form is refused, never repaired. [max_depth] bounds value nesting,
   [Some 1024] by default; [None] removes the bound. A value that repeats on
   the current path is refused as [Cycle]. *)
val write_value :
  ?max_depth:int option -> Value.t -> (string, Value.error) result

(* Writes a trace in the contract member order vars, states, #meta, loop,
   params and then the members beyond the five. Metadata, the loop index and
   the members beyond the five are rendered as carried. [max_depth] has the
   same meaning and default as [write_value], counted from each value's root. *)
val write_trace :
  ?max_depth:int option -> Reader.trace -> (string, Value.error) result
