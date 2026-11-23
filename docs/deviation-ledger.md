# Deviation ledger

Each entry states what the library does, the evidence for it and the reason. The
ledger is closed: an entry outside this list is not a deviation for this library.

1. **The unit form `{"tag":"UNIT"}` is accepted and written back.** Evidence:
   the reader cell `value: variant and unit readings`, the writer cell `form:
   unit` and the fixture `roundtrip-unit.json`. Reason: ADR-015's record rule
   admits a one-key object as a record. The unit reading is the one the anchor
   consumer and the ecosystem take, so the library carries it as a constructor
   and writes it back. This is the one accommodation in the ledger.

2. **A duplicate object member name is refused at every decoded depth.**
   Evidence: the parse cell `duplicates: three depths, order preserved` shows
   that the parse stage retains duplicates, and the reader cells `value:
   duplicate members at three depths` and `trace: duplicate members` show the
   refusals. Reason: ADR-015 is silent on duplicates, and JSON text with a
   duplicate name is still JSON. A value type cannot represent both values, so
   the value stage refuses the input.

3. **An empty `vars` array and an empty name inside `vars` are refused.**
   Evidence: the reader cell `trace: vars rules` and the class-15 row of the
   cell `refusals: class map`. Reason: ADR-015 requires an array of strings and
   requires neither the array nor a name to be non-empty. A trace with no
   variable name cannot carry a state, so the library refuses it.

4. **A standalone `#bigint` value with non-canonical text is refused.** The
   spellings are a leading zero (`007`, `00`) and `-0`. Evidence: the reader
   cell `value: integer text`, which crosses the standalone and shape-member
   cases. Reason: ADR-015's grammar `[-][0-9]+` admits those spellings, and the
   library refuses them on a standalone value. Text inside the `{s,e,c}` shape
   passes the grammar and is preserved verbatim.

5. **A structurally malformed exact three-key `{s,e,c}` object is refused at an
   `int` position.** Structural malformation here is shape only: `s` or `e` is
   not a `#bigint` object, or `c` is not an array of `#bigint` objects. A
   missing key makes the object a record, which the library forwards. Evidence:
   the reader cells `value: integer shape refusals` and `value: integer shape
   forwarding`. Reason: ADR-015 permits the object as a record. The library
   preserves the exact three-key object as an ordered record and validates its
   structural contract, so a wrong member form is a format refusal with a name
   and a location.

6. **The same structural refusal fires at every other position.** Evidence: the
   reader cells `value: integer shape refusals` and `value: integer shape
   forwarding`, which run the same inputs at a non-`int` position and at a
   record-typed position. Reason: the shape rule is type-blind. A structurally
   malformed exact three-key object is refused wherever the exact shape appears.
   The consumer assigns the class at its own position.

7. **A malformed variant reports class 13 at a position that is neither a
   variant nor a record.** An exact two-key `tag`/`value` object with a
   non-string `tag` stays a record with an ordered field list. Evidence: the
   anchor integration cell `taxonomy: malformed variant position` and the
   library cell `value: variant and unit readings`. Reason: the library is
   type-blind and keeps the field list, so the consumer can apply its own
   malformed-variant rule at a variant position and its type check elsewhere.
   The anchor consumer reads this recording and reports class 10 at a variant
   position and class 13 at any other non-record position.

8. **A state `#meta.index` that is not an integer is refused.** Evidence: the
   reader cell `trace: state meta and index`. Reason: ADR-015 says that a
   state's `#meta` may be an arbitrary object, so a non-integer index is
   ADR-legal content. The library refuses it under the shape rule for the state
   metadata, because the index is an ordinal in every producer it serves.

9. **Non-canonical decimal text inside the `{s,e,c}` shape is refused on
   write.** The reader accepts that text and preserves it verbatim. Evidence:
   the writer cell `refusal: chunk text reads but does not write`, which pairs a
   successful read with a refused write. Reason: ADR-015's grammar admits every
   such spelling and its record rule permits the object, so the refusal is a
   deviation in the write direction. The writer refuses rather than repairs, so
   an emitted trace always carries canonical text. An accepted trace that
   carries such text is not writable.

10. **A bare JSON `null` at a value position is refused.** Evidence: the reader
    cell `value: null and bare number` and the value-type cell `no null: the
    form universe`. Reason: ADR-015 lists eleven expression forms and none is a
    null. ADR-015 says that a variant's `value` may be of any type, so a null
    there is ADR-legal content. In the other expression positions the status of
    a null is a reading, and the library takes that reading. The value type
    carries no null constructor.
