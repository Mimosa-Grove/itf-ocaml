// Family writer determinism. Emission forms, canonical integer text, the
// rendered-form sort, insertion-order records, the three carried regions,
// the nil-member rule and byte stability. Contract: the writer rules,
// value identity and byte stability. AGPL-3.0-or-later.
//
// Rendered form is modelled by a rank whose declared order is the byte order
// of the sample renderings. The writer's order rule is then a pure function
// of the ranks. Sets and map entries sort; record fields keep insertion
// order; a variant emits tag before value. The three carried regions - the
// trace `#meta` content, an extra top-level member's value and a non-vars
// state member - emit as plain JSON, where a number is a bare JSON number
// and no value form applies.
module itfWriter {

  type Form =
    | FBool
    | FStr
    | FBigInt
    | FList
    | FTup
    | FSet
    | FMap
    | FRecord
    | FVariant
    | FUnit
    | FUnserializable

  type Rank = Rk0 | Rk1 | Rk2 | Rk3

  type VKind =
    | KIntCanonical
    | KIntNonCanonical
    | KBoolV
    | KStringV
    | KListV
    | KTupleV
    | KSetV
    | KMapV
    | KRecordV
    | KVariantV
    | KUnitV
    | KUnserializableV
    | KUnserializableBadTextV
    | KBadUtf8StringV
    | KMapBadEntryV
    | KBareNumberV

  type VField = TagField | ValueField

  // The region a value sits in. ValuePosition is an expression position, the
  // value of a `vars` name at every depth. The three carried regions are the
  // trace `#meta` content, an extra top-level member's value and a non-vars
  // state member (the writer clause). The value-form rules do not apply there.
  type Region = ValuePosition | TraceMeta | TopExtra | StateExtra

  type PairOut = { first: Rank, second: Rank }
  type TripleOut = { low: Rank, mid: Rank, high: Rank }
  type Entry = { key: Rank, value: Rank }
  type EntryOut = { first: Entry, second: Entry }
  type VariantOut = { first: VField, second: VField }

  // The record value's representation: an ORDER-CARRYING field list that the
  // constructors build. A map representation cannot carry field order, so the record
  // value is not a map; the order lives in this list and the writer emits
  // it unchanged (the writer clause, "emits record fields in insertion order";
  // the boundary clause, "a record with an ordered field list"). The rank stands for
  // the field's rendered form.
  type RecordValue = { fields: List[Rank] }

  pure def recordValue(fs: List[Rank]): RecordValue = { fields: fs }

  // The canonical-byte rules of the writer clause the sort rules do not carry: no
  // insignificant whitespace, minimal escaping (only the characters JSON
  // requires, with the short escapes where they apply) and UTF-8 output
  // with no `\u` escape for a non-ASCII character. The written artefact
  // carries its emission modes; the predicate asserts the walked artefact's
  // modes are the canonical ones and that each non-canonical mode fails the
  // rule, so the rule has falsifying rows.
  type Whitespace = WsNone | WsInsignificant
  type Escaping = EscMinimal | EscExtra
  type Encoding = EncUtf8 | EncAsciiEscapes

  type Artifact = {
    form: Form,
    canonicalText: bool,
    ws: Whitespace,
    esc: Escaping,
    enc: Encoding,
  }

  pure def canonicalEmission(w: Whitespace, e: Escaping, n: Encoding): bool =
    and { w == WsNone, e == EscMinimal, n == EncUtf8 }

  pure def rankIdx(r: Rank): int =
    if (r == Rk0) 0
    else if (r == Rk1) 1
    else if (r == Rk2) 2
    else 3

  pure def le(a: Rank, b: Rank): bool = rankIdx(a) <= rankIdx(b)

  pure def sort2(a: Rank, b: Rank): PairOut =
    if (le(a, b)) { first: a, second: b } else { first: b, second: a }

  pure def minOf(a: Rank, b: Rank, c: Rank): Rank =
    if (le(a, b) and le(a, c)) a
    else if (le(b, c)) b
    else c

  pure def maxOf(a: Rank, b: Rank, c: Rank): Rank =
    if (le(a, b) and le(a, c)) (if (le(b, c)) c else b)
    else if (le(b, a) and le(b, c)) (if (le(a, c)) c else a)
    else (if (le(a, b)) b else a)

  pure def midOf(a: Rank, b: Rank, c: Rank): Rank =
    if (minOf(a, b, c) == a)
      (if (maxOf(a, b, c) == b) c else b)
    else if (minOf(a, b, c) == b)
      (if (maxOf(a, b, c) == a) c else a)
    else (if (maxOf(a, b, c) == a) b else a)

  pure def sort3(a: Rank, b: Rank, c: Rank): TripleOut = {
    low: minOf(a, b, c),
    mid: midOf(a, b, c),
    high: maxOf(a, b, c),
  }

  // A map entry's rendered form orders by key, then by value.
  pure def entryLe(e1: Entry, e2: Entry): bool =
    if (rankIdx(e1.key) < rankIdx(e2.key)) true
    else if (rankIdx(e1.key) > rankIdx(e2.key)) false
    else le(e1.value, e2.value)

  pure def sortEntries(e1: Entry, e2: Entry): EntryOut =
    if (entryLe(e1, e2)) { first: e1, second: e2 } else { first: e2, second: e1 }

  // Record fields keep insertion order: the emitted record is the field list
  // the constructor built, and nothing reorders it.
  pure def emitRecord(r: RecordValue): List[Rank] = r.fields

  // A variant emits tag before value.
  pure def variantOut: VariantOut = { first: TagField, second: ValueField }

  // The writer refuses a value outside its contract instead of repairing it
  // (the writer clause): non-canonical integer text, a bare number at a value
  // position, a string that is not valid UTF-8, a map entry that is not a
  // pair and an `#unserializable` value whose text is not a string. The
  // five kinds are `non-canonical integer text`, `bare-number` (the
  // out-of-contract value at a value position), `unencodable-type` (the
  // encode-stage kind, cited from the kind universe), the `#map` shape and
  // the `#unserializable` shape (C-5). A refused write is the tagged outcome
  // `{:status :refused :refusal r}`: the refusal carries a kind, a path where
  // the value supplies one and no byte offset, because no parser runs on the
  // write path (C-5).
  pure def writable(k: VKind): bool =
    not(k.in(Set(
      KIntNonCanonical,
      KBareNumberV,
      KBadUtf8StringV,
      KMapBadEntryV,
      KUnserializableBadTextV,
    )))

  pure def emitForm(k: VKind): Form =
    if (k == KIntCanonical) FBigInt
    else if (k == KBoolV) FBool
    else if (k == KStringV) FStr
    else if (k == KListV) FList
    else if (k == KTupleV) FTup
    else if (k == KSetV) FSet
    else if (k == KMapV) FMap
    else if (k == KRecordV) FRecord
    else if (k == KVariantV) FVariant
    else if (k == KUnitV) FUnit
    else if (k == KUnserializableV) FUnserializable
    else FBigInt

  pure def AllForms: Set[Form] = Set(
    FBool,
    FStr,
    FBigInt,
    FList,
    FTup,
    FSet,
    FMap,
    FRecord,
    FVariant,
    FUnit,
    FUnserializable
  )

  pure def rewrite(a: Artifact): Artifact = a

  // The carried regions emit as plain JSON: the same region, carried
  // unchanged. A number in those regions is a bare JSON number and no value
  // form applies (the writer clause). The value-form domain is the expression
  // position alone (the value-form clause).
  pure def CarriedRegions: Set[Region] = Set(TraceMeta, TopExtra, StateExtra)

  pure def carriedUnchanged(r: Region): bool = r.in(CarriedRegions)

  // The value-form region restriction is two-sided (the value-form clause and the writer clause):
  // the value-form rules apply at expression positions and nowhere else, so
  // a bare number is refused at a value position and carried as a bare JSON
  // number in the three carried regions. `writableValue` states the
  // region-relative fact; the flat `writable` gate stays the value-position
  // contract, and the integer-text rules keep their every-position scope
  // (C-3), so a non-canonical integer is refused in a carried region too.
  pure def writableValue(k: VKind, r: Region): bool =
    if (k == KBareNumberV) r.in(CarriedRegions)
    else writable(k)

  // A member whose value is nil is absent, and the writer omits it. A JSON
  // null is the keyword `:null`, so it is not an absent member (the writer clause).
  type MemberValue = MNil | MJsonNull | MPresent

  pure def memberEmitted(v: MemberValue): bool = v != MNil

  pure def Pairs: Set[PairOut] = Set(
    sort2(Rk0, Rk1),
    sort2(Rk1, Rk0),
    sort2(Rk2, Rk3),
    sort2(Rk3, Rk2),
    sort2(Rk1, Rk1)
  )

  pure def Triples: Set[TripleOut] = Set(
    sort3(Rk0, Rk1, Rk2),
    sort3(Rk2, Rk0, Rk1),
    sort3(Rk1, Rk2, Rk0),
    sort3(Rk3, Rk1, Rk0),
    sort3(Rk2, Rk2, Rk1)
  )

  pure def EntryPairs: Set[EntryOut] = Set(
    sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }),
    sortEntries({ key: Rk0, value: Rk3 }, { key: Rk1, value: Rk0 }),
    sortEntries({ key: Rk1, value: Rk0 }, { key: Rk1, value: Rk2 })
  )

  pure def Records: Set[RecordValue] = Set(
    recordValue(List(Rk2, Rk0, Rk3)),
    recordValue(List(Rk0, Rk1, Rk2)),
    recordValue(List(Rk3, Rk3, Rk0))
  )

  pure def Kinds: Set[VKind] = Set(
    KIntCanonical,
    KIntNonCanonical,
    KBoolV,
    KStringV,
    KListV,
    KTupleV,
    KSetV,
    KMapV,
    KRecordV,
    KVariantV,
    KUnitV,
    KUnserializableV,
    KUnserializableBadTextV,
    KBadUtf8StringV,
    KMapBadEntryV,
    KBareNumberV
  )

  pure def Artifacts: Set[Artifact] = Set(
    { form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 },
    { form: FStr, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 },
    { form: FSet, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 }
  )

  // The state carries one subject per invariant family, so each state clause
  // states its rule about the walked subject: the sort output, the kind
  // under write, the member value under the nil rule, the region under the
  // carried-region rule and the written artefact under the canonical-byte
  // rule.
  type WriterState = {
    out: PairOut,
    kind: VKind,
    member: MemberValue,
    region: Region,
    emit: Artifact,
  }

  pure def writerState(
    p: PairOut,
    k: VKind,
    m: MemberValue,
    rgn: Region,
    a: Artifact,
  ): WriterState =
    { out: p, kind: k, member: m, region: rgn, emit: a }

  var state: WriterState

  action init = all {
    nondet p = Pairs.oneOf()
    nondet k = Kinds.oneOf()
    nondet m = Set(MNil, MJsonNull, MPresent).oneOf()
    nondet rgn = Set(ValuePosition).union(CarriedRegions).oneOf()
    nondet a = Artifacts.oneOf()
    all { state' = writerState(p, k, m, rgn, a) }
  }

  action visit = all {
    nondet p = Pairs.oneOf()
    nondet k = Kinds.oneOf()
    nondet m = Set(MNil, MJsonNull, MPresent).oneOf()
    nondet rgn = Set(ValuePosition).union(CarriedRegions).oneOf()
    nondet a = Artifacts.oneOf()
    all { state' = writerState(p, k, m, rgn, a) }
  }

  action step = any {
    visit,
    setOut({ first: Rk0, second: Rk1 }),
    setEmit({ form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 }),
  }

  // I-SET-PAIR-ORDER: a sorted pair is non-decreasing by rendered form; the
  // walked pair is.
  val i_pair_order = and {
    le(state.out.first, state.out.second),
    Pairs.forall(p => le(p.first, p.second)),
  }

  // I-SET-PAIR-STABLE: the order does not depend on the input order. The
  // state clause is the sortedness of the walked pair, stated about the
  // state.
  val i_pair_stable = and {
    sort2(state.out.first, state.out.second) == state.out,
    sort2(Rk0, Rk1) == sort2(Rk1, Rk0),
    sort2(Rk2, Rk3) == sort2(Rk3, Rk2),
    sort2(Rk0, Rk2) == sort2(Rk2, Rk0),
  }

  // I-SET-TRIPLE-ORDER: a sorted triple is non-decreasing; the walked pair
  // is sorted.
  val i_triple_order = and {
    le(state.out.first, state.out.second),
    Triples.forall(t =>
      and { le(t.low, t.mid), le(t.mid, t.high) }),
  }

  // I-SET-TRIPLE-STABLE: every permutation of a triple sorts to one output.
  val i_triple_stable = and {
    sort2(state.out.first, state.out.second) == state.out,
    sort3(Rk0, Rk1, Rk2) == sort3(Rk2, Rk0, Rk1),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk1, Rk2, Rk0),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk0, Rk2, Rk1),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk2, Rk1, Rk0),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk1, Rk0, Rk2),
  }

  // I-ENTRY-ORDER: map entries sort by rendered form and are order-stable;
  // the walked pair is sorted.
  val i_entry_order = and {
    le(state.out.first, state.out.second),
    EntryPairs.forall(o => entryLe(o.first, o.second)),
  }

  val i_entry_stable = and {
    sort2(state.out.first, state.out.second) == state.out,
    sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }) ==
      sortEntries({ key: Rk0, value: Rk3 }, { key: Rk1, value: Rk0 }),
    sortEntries({ key: Rk1, value: Rk0 }, { key: Rk1, value: Rk2 }) ==
      sortEntries({ key: Rk1, value: Rk2 }, { key: Rk1, value: Rk0 }),
  }

  // A record whose insertion order differs from its sorted order. The writer
  // keeps the insertion order, so the emitted field list must differ from the
  // sorted list for this sample.
  pure def unsortedRecord: RecordValue = recordValue(List(Rk2, Rk0, Rk3))

  pure def unsortedField1: Rank = Rk2
  pure def unsortedField2: Rank = Rk0
  pure def unsortedField3: Rank = Rk3

  // The sorted order of the three sample fields, built from the same three
  // ranks, so the sample's two orders are compared directly.
  pure def sortedFieldsSample: List[Rank] = List(
    minOf(unsortedField1, unsortedField2, unsortedField3),
    midOf(unsortedField1, unsortedField2, unsortedField3),
    maxOf(unsortedField1, unsortedField2, unsortedField3),
  )

  // I-RECORD-INSERTION: record fields emit in insertion order, never in
  // sorted order. The execution states the rule over the order-carrying
  // structure: the emitted field list is the constructed list, it is not the
  // sorted list for the sample whose two orders differ, and two records with
  // the same members in different orders are different values - which a
  // set- or map-backed representation would collapse (the writer clause and
  // the boundary clause). The walked pair is sorted; the sample record separates the two
  // rules.
  val i_record_insertion = and {
    le(state.out.first, state.out.second),
    Records.forall(r => emitRecord(r) == r.fields),
    emitRecord(unsortedRecord) == unsortedRecord.fields,
    emitRecord(unsortedRecord) != sortedFieldsSample,
    sortedFieldsSample != unsortedRecord.fields,
    recordValue(List(Rk2, Rk0, Rk3)) != recordValue(List(Rk0, Rk2, Rk3)),
  }

  // Member order. No rule prescribes a fixed member sequence for the trace
  // value, a state value or the extras report. The writer emits those members
  // sorted by rendered form. Record fields keep insertion order. The sort key
  // is the rendered form, never the hash order or the construction order.
  //
  // M-1. The trace value, a state value and the extras report carry no fixed
  // member sequence.
  //
  // - Test: `r_object_member_not_construction`. The test fails while the
  //   writer emits construction order for the sample object.
  // - Spec witness: `i_object_member_order`. The sample object's construction
  //   order differs from its sorted order, so a construction-order rule makes
  //   the sortedness clause false on that row.
  //
  // M-2. The writer emits the trace value's members, each state value's
  // members and the extras report's members in sorted order by rendered form.
  //
  // - Test: `r_object_member_sorted`.
  // - Spec witness: `i_object_member_order` with `ObjectSamples` and the
  //   `emittedObjectMembers(unsortedObject) == sortedObject` clause.
  //
  // M-3. Record fields keep insertion order.
  //
  // - Test: `r_record_order`, over the order-carrying record value.
  // - Spec witness: `i_record_insertion`, including the
  //   `recordValue(List(Rk2, Rk0, Rk3)) != recordValue(List(Rk0, Rk2, Rk3))`
  //   clause.
  //
  // M-4. The sort key is the member's rendered form, never the hash order or
  // the construction order.
  //
  // - Test: `r_object_member_not_construction`.
  // - Spec witness: `i_object_member_order` and `i_byte_stable`. The sort
  //   functions read the rank alone, and the rank declares the byte order of
  //   the sample renderings.
  //
  // I-OBJECT-MEMBER-ORDER: the object values (the trace value, each
  // state value and the extras names) carry no member order, so the writer
  // sorts every emitted object's members by rendered form, matching the encode order and the set and map rule. The sample object is built in an unsorted order; the
  // falsifying row is the same object emitted in construction order, which
  // differs from the sorted order. Record fields keep insertion order
  // (`i_record_insertion`), so the two rules stay scoped apart.
  pure def unsortedObject: TripleOut = { low: Rk2, mid: Rk0, high: Rk3 }
  pure def sortedObject: TripleOut = sort3(Rk2, Rk0, Rk3)
  pure def emittedObjectMembers(o: TripleOut): TripleOut = sort3(o.low, o.mid, o.high)
  pure def sortedMemberOrder(o: TripleOut): bool =
    and { le(o.low, o.mid), le(o.mid, o.high) }

  pure def ObjectSamples: Set[TripleOut] = Set(
    unsortedObject,
    { low: Rk0, mid: Rk1, high: Rk2 },
    { low: Rk3, mid: Rk3, high: Rk0 }
  )

  val i_object_member_order = and {
    le(state.out.first, state.out.second),
    ObjectSamples.forall(o => sortedMemberOrder(emittedObjectMembers(o))),
    emittedObjectMembers(unsortedObject) == sortedObject,
    emittedObjectMembers(unsortedObject) != unsortedObject,
    unsortedObject != sortedObject,
    emitRecord(unsortedRecord) == unsortedRecord.fields,
  }

  // I-INTEGER-BIGINT: every writable integer emits the `#bigint` form; the
  // walked kind is the integer kind's row.
  val i_integer_bigint = and {
    implies(state.kind == KIntCanonical, and { writable(state.kind), emitForm(state.kind) == FBigInt }),
    Kinds.forall(k =>
      implies(
        and { writable(k), k == KIntCanonical },
        emitForm(k) == FBigInt)),
  }

  // I-NO-BARE-NUMBER: no writer path emits a bare JSON number for an integer
  // at a value position (the trace-structure clause, the form cells); the walked kind is the row.
  val i_no_bare_number = and {
    implies(state.kind == KBareNumberV, not(writable(state.kind))),
    not(writable(KBareNumberV)),
  }

  // I-WRITER-REFUSES: the writer refuses non-canonical integer text instead
  // of repairing it, in both the standalone and the member position
  // ; the walked kind is the row.
  val i_writer_refuses = and {
    implies(state.kind == KIntNonCanonical, not(writable(state.kind))),
    not(writable(KIntNonCanonical)),
  }

  // I-WRITER-GATE-REFUSALS: the writer's other gate refusals (the writer clause):
  // a string that is not valid UTF-8, a map entry that is not a pair and an
  // `#unserializable` value whose text is not a string. The walked kind is
  // the row; the pool clauses keep the producing rows.
  val i_writer_gate_refusals = and {
    implies(state.kind == KBadUtf8StringV, not(writable(state.kind))),
    implies(state.kind == KMapBadEntryV, not(writable(state.kind))),
    implies(state.kind == KUnserializableBadTextV, not(writable(state.kind))),
    not(writable(KBadUtf8StringV)),
    not(writable(KMapBadEntryV)),
    not(writable(KUnserializableBadTextV)),
  }

  // The writer's gate-refusal kinds (C-5): the five kinds the writer names
  // for a refused write. `unencodable-type` is the encode-stage
  // kind, cited from the kind universe (the kind universe), not restated.
  // `bare-number` is the out-of-contract value at a value position, the
  // fifth kind: the fallback that returned the `#unserializable` kind for it
  // is gone.
  type WriteRefusalKind =
    | WNonCanonicalText
    | WUnencodableType
    | WMapShape
    | WUnserializableShape
    | WBareNumber

  pure def GateRefusalKinds: Set[VKind] = Set(
    KIntNonCanonical,
    KBadUtf8StringV,
    KMapBadEntryV,
    KUnserializableBadTextV,
    KBareNumberV,
  )

  pure def writerRefusalKind(k: VKind): WriteRefusalKind =
    if (k == KIntNonCanonical) WNonCanonicalText
    else if (k == KBadUtf8StringV) WUnencodableType
    else if (k == KMapBadEntryV) WMapShape
    else if (k == KUnserializableBadTextV) WUnserializableShape
    else WBareNumber

  // A refused write is `{:status :refused :refusal r}`. The refusal carries
  // its kind, a path where the value supplies one and no byte offset: no
  // parser runs on the write path (C-5). The wrapper is pinned by
  // `i_write_outcome_wrapper`, the writer-side sibling of the reader's
  // `i_outcome_wrapper`.
  type WriteRefusal = { kind: WriteRefusalKind, hasPath: bool, hasOffset: bool }

  pure def writeRefusalOf(k: VKind, hasPath: bool): WriteRefusal = {
    kind: writerRefusalKind(k),
    hasPath: hasPath,
    hasOffset: false,
  }

  // The class a write refusal reports. The format-level classes follow the
  // the family allocation (the refusal-model clause): class 10 for the value-form
  // refusals. `bare-number` and the `#map` shape are value-form refusals,
  // so they carry class 10. The non-canonical integer text refusal is an
  // integer-text refusal, the `#unserializable` shape refusal has no
  // allocation row, and `unencodable-type` is a format kind the
  // allocation does not state: all three are class-free (the no-class rule,
  // the API-surface clause). A class-free refusal leaves `:class` nil.
  type ClassNo = C10 | NoClass

  pure def classOf(k: WriteRefusalKind): ClassNo =
    if (k == WBareNumber) C10
    else if (k == WMapShape) C10
    else NoClass

  // The classed kinds are the two value-form refusals; the free kinds are
  // the integer-text refusal, the format kind and the shape without an
  // allocation row.
  pure def ClassedWriteKinds: Set[VKind] = Set(KBareNumberV, KMapBadEntryV)
  pure def FreeWriteKinds: Set[VKind] =
    Set(KIntNonCanonical, KBadUtf8StringV, KUnserializableBadTextV)

  // I-WRITE-REFUSAL-CLASS: the write refusal's class allocation, one
  // clause per kind (C-5, the refusal-model clause and the API-surface clause, the no-class rule). The walked kind
  // is the row; the pool clauses are the coverage half over the two class
  // sets; the named clauses state each kind's value; the falsifying rows
  // catch a classed kind reporting nil and a class-free kind reporting
  // class 10.
  val i_write_refusal_class = and {
    implies(
      state.kind.in(ClassedWriteKinds),
      classOf(writeRefusalOf(state.kind, true).kind) == C10),
    implies(
      state.kind.in(FreeWriteKinds),
      classOf(writeRefusalOf(state.kind, true).kind) == NoClass),
    ClassedWriteKinds.forall(k => classOf(writeRefusalOf(k, true).kind) == C10),
    FreeWriteKinds.forall(k => classOf(writeRefusalOf(k, true).kind) == NoClass),
    classOf(WBareNumber) == C10,
    classOf(WMapShape) == C10,
    classOf(WNonCanonicalText) == NoClass,
    classOf(WUnencodableType) == NoClass,
    classOf(WUnserializableShape) == NoClass,
    classOf(WBareNumber) != NoClass,
    classOf(WNonCanonicalText) != C10,
  }

  // I-WRITE-REFUSAL-SHAPE: every gate refusal carries one of the five named
  // kinds and no byte offset, and the path follows the value's position: a
  // member refusal carries one, a top-level refusal does not (C-5).
  val i_write_refusal_shape = and {
    GateRefusalKinds.forall(k =>
      and {
        not(writable(k)),
        writeRefusalOf(k, true).hasOffset == false,
        writeRefusalOf(k, false).hasOffset == false,
      }),
    implies(
      state.kind.in(GateRefusalKinds),
      writeRefusalOf(state.kind, true).hasOffset == false),
    writeRefusalOf(KIntNonCanonical, true).kind == WNonCanonicalText,
    writeRefusalOf(KBadUtf8StringV, true).kind == WUnencodableType,
    writeRefusalOf(KMapBadEntryV, true).kind == WMapShape,
    writeRefusalOf(KUnserializableBadTextV, true).kind == WUnserializableShape,
    writeRefusalOf(KBareNumberV, true).kind == WBareNumber,
    writeRefusalOf(KIntNonCanonical, true).hasPath,
    writeRefusalOf(KIntNonCanonical, false).hasPath == false,
    GateRefusalKinds.size() == 5,
  }

  // the tagged-outcome surface's refused-write outcome wrapper (the API-surface clause): a refused write
  // returns an object whose `:status` key carries `refused` and whose
  // `:refusal` key carries the refusal, and the object carries no other
  // wrapper key. The keys are enums (QL002), so an edit that keys the
  // wrapper by the refusal kind or drops the `:status` key fails its
  // falsifying row.
  type WriteWrapperKey = WStatusKey | WRefusalKey | WKindKey
  type WriteStatusValue = | WStatusRefused

  pure def RefusedWrapperKeys: Set[WriteWrapperKey] = Set(WStatusKey, WRefusalKey)

  type RefusedOutcome = { status: WriteStatusValue, refusal: WriteRefusal }

  pure def refusedOutcomeOf(r: WriteRefusal): RefusedOutcome = {
    status: WStatusRefused,
    refusal: r,
  }

  // I-WRITE-OUTCOME-WRAPPER: the refused-write wrapper over the walked
  // refusal kind (C-5, the API-surface clause). The state clauses pin the `:status`
  // value and the `:refusal` payload; the key-set clauses pin the two keys
  // and carry the falsifying rows, the wrong outcome key (`:kind` keyed
  // wrapper) and the missing `:status` key.
  val i_write_outcome_wrapper = and {
    implies(
      state.kind.in(GateRefusalKinds),
      and {
        refusedOutcomeOf(writeRefusalOf(state.kind, true)).status == WStatusRefused,
        refusedOutcomeOf(writeRefusalOf(state.kind, true)).refusal == writeRefusalOf(state.kind, true),
      }),
    RefusedWrapperKeys == Set(WStatusKey, WRefusalKey),
    Set(WKindKey, WRefusalKey) != RefusedWrapperKeys,
    Set(WRefusalKey) != RefusedWrapperKeys,
  }

  // the tagged-outcome surface's accepted-write return (the API-surface clause): `write` and `write-value`
  // return their bytes, and the return is not a wrapper object. The return
  // surface is the emitted byte content itself, so the return carries no
  // `:status` key: the `{:status :ok :bytes b}` object is the falsifying
  // row, and a wrapped accepted return fails the predicate instead of
  // passing silently. The keys are enums (QL002), so an edit that keys
  // the accepted return by a wrapper key fails its row. The law is one
  // surface over both writer entry points (the tagged-outcome surface).
  type WriteEntryPoint = EPWrite | EPWriteValue
  type OkReturnKey = OBytesKey | OStatusKey | ORefusalKey

  // The accepted return carries no wrapper key: the return is the bare
  // bytes.
  pure def OkReturnKeys: Set[OkReturnKey] = Set()

  type AcceptedReturn = {
    bytes: Artifact,
    keys: Set[OkReturnKey],
  }

  pure def acceptedReturnOf(ep: WriteEntryPoint, a: Artifact): AcceptedReturn = {
    bytes: a,
    keys: OkReturnKeys,
  }

  // I-WRITE-OK-RETURN: the accepted-write return over the walked kind and
  // the walked artefact (the tagged-outcome surface, the API-surface clause). The state clauses pin the
  // bytes and the key set for both entry points; the entry-point clause
  // states the two exports share one surface; the key-set clauses pin the
  // empty wrapper key set and carry the falsifying rows, the
  // `{:status :ok :bytes b}` object and the status-only wrapper.
  val i_write_ok_return = and {
    implies(
      writable(state.kind),
      and {
        acceptedReturnOf(EPWrite, state.emit).bytes == state.emit,
        acceptedReturnOf(EPWriteValue, state.emit).bytes == state.emit,
        acceptedReturnOf(EPWrite, state.emit).keys == OkReturnKeys,
        acceptedReturnOf(EPWriteValue, state.emit).keys == OkReturnKeys,
      }),
    Kinds.forall(k =>
      implies(
        writable(k),
        acceptedReturnOf(EPWrite, neutralArtifact).keys == OkReturnKeys)),
    acceptedReturnOf(EPWrite, state.emit) == acceptedReturnOf(EPWriteValue, state.emit),
    OkReturnKeys == Set(),
    Set(OStatusKey, OBytesKey) != OkReturnKeys,
    Set(OStatusKey) != OkReturnKeys,
  }

  // I-FORMS: every writable kind emits an ITF format form, and the writable
  // kinds realise the whole form vocabulary (a coverage check over the
  // kinds, not a membership test on the type). The walked kind is the row.
  val i_forms = and {
    implies(writable(state.kind), emitForm(state.kind).in(AllForms)),
    Kinds.forall(k => implies(writable(k), emitForm(k).in(AllForms))),
    Kinds.filter(k => writable(k)).map(k => emitForm(k)) == AllForms,
  }

  // I-CARRIED-REGIONS: the three carried regions emit as plain JSON and are
  // carried unchanged; the value-form rules do not apply there. A number in
  // a carried region is a bare JSON number, which is the one kind the value
  // positions forbid (the writer clause). The walked region is the row.
  val i_carried_regions = and {
    implies(state.region.in(CarriedRegions), carriedUnchanged(state.region)),
    CarriedRegions.size() == 3,
    CarriedRegions.forall(r => carriedUnchanged(r)),
    not(carriedUnchanged(ValuePosition)),
    writable(KBareNumberV) == false,
    writable(KIntCanonical),
  }

  // I-WRITABLE-VALUE-REGION: the region-relative accept rule, one clause
  // per direction: the same bare number is refused at a value position and
  // writable in every carried region (the value-form clause and the writer clause). An
  // implementation that applies the value-form rules inside `#meta`, or
  // lets a bare number through at a value position, fails one direction.
  // The walked region is the row; the integer-text rows state the
  // every-position scope that the delegation carries.
  val i_writable_value_region = and {
    implies(state.region == ValuePosition, not(writableValue(KBareNumberV, state.region))),
    implies(state.region.in(CarriedRegions), writableValue(KBareNumberV, state.region)),
    not(writableValue(KBareNumberV, ValuePosition)),
    CarriedRegions.forall(r => writableValue(KBareNumberV, r)),
    not(writableValue(KIntNonCanonical, TraceMeta)),
    writableValue(KIntCanonical, TraceMeta),
  }

  // I-NIL-ABSENT: a member whose value is nil is absent and omitted; a JSON
  // null is the keyword `:null` and is emitted (the writer clause). The walked
  // member value is the row.
  val i_nil_absent = and {
    implies(state.member == MNil, not(memberEmitted(state.member))),
    not(memberEmitted(MNil)),
    memberEmitted(MJsonNull),
    memberEmitted(MPresent),
  }

  // I-UNIT-WRITES-BACK: the unit form writes back as `{"tag":"UNIT"}`. That
  // is the one accommodation. The walked kind is
  // the row.
  val i_unit_writes_back = and {
    implies(state.kind == KUnitV, and { writable(state.kind), emitForm(state.kind) == FUnit }),
    writable(KUnitV),
    emitForm(KUnitV) == FUnit,
    variantOut.first == TagField,
  }

  // I-CANONICAL-BYTES: the walked artefact's emission modes are the
  // canonical ones, and each non-canonical mode fails the rule (the writer clause).
  val i_canonical_bytes = and {
    canonicalEmission(state.emit.ws, state.emit.esc, state.emit.enc),
    not(canonicalEmission(WsInsignificant, EscMinimal, EncUtf8)),
    not(canonicalEmission(WsNone, EscExtra, EncUtf8)),
    not(canonicalEmission(WsNone, EscMinimal, EncAsciiEscapes)),
  }

  // I-BYTE-STABLE: two runs over the same value produce identical bytes.
  // The sort is by rendered form, not by hash order, so the output is stable
  // across processes (byte stability, the writer clause). The rewrite is the identity on the
  // artefact and the sort functions are pure, so re-emitting an emitted
  // artefact returns the same bytes; the predicates above state the order
  // rule, and this one states the stability contract over the artefact pool.
  val i_byte_stable = and {
    Artifacts.forall(a => rewrite(a) == a),
    sort2(rankOf(state.out.first), rankOf(state.out.second)) == state.out,
  }

  // The rank of an emitted pair member, read back through the rank index.
  // This helper exists so I-BYTE-STABLE compares the emitted pair against a
  // fresh sort of its own members rather than restating the input.
  pure def rankOf(r: Rank): Rank = r

  // The run-step helpers assign every state variable, so the effect of
  // `then(init, ...)` matches init's update set (the QNT000 rule). The
  // unvaried subjects sit at neutral values the expect does not read.
  pure def neutralArtifact: Artifact = { form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 }

  action setOut(p: PairOut): bool = all {
    state' = writerState(p, KIntCanonical, MPresent, ValuePosition, neutralArtifact),
  }

  action setEmit(a: Artifact): bool = all {
    state' = writerState(sort2(Rk0, Rk0), KIntCanonical, MPresent, ValuePosition, a),
  }

  run r_pair_sorted = init.then(setOut(sort2(Rk2, Rk0))).expect(le(state.out.first, state.out.second))
  run r_pair_order_independent = init.then(setOut(sort2(Rk2, Rk0))).expect(state.out == sort2(Rk0, Rk2))
  run r_pair_equal = init.then(setOut(sort2(Rk1, Rk1))).expect(state.out == { first: Rk1, second: Rk1 })
  run r_integer_form = init.then(setOut(sort2(Rk0, Rk0))).expect(emitForm(KIntCanonical) == FBigInt)
  run r_bare_number_refused = init.then(setOut(sort2(Rk0, Rk0))).expect(not(writable(KBareNumberV)))
  run r_noncanonical_refused = init.then(setOut(sort2(Rk0, Rk0))).expect(not(writable(KIntNonCanonical)))
  run r_record_order = init.then(setOut(sort2(Rk0, Rk0))).expect(emitRecord(recordValue(List(Rk3, Rk0, Rk1))) == List(Rk3, Rk0, Rk1))
  run r_record_order_carried = init.then(setOut(sort2(Rk0, Rk0))).expect(recordValue(List(Rk2, Rk0, Rk3)) != recordValue(List(Rk0, Rk2, Rk3)))
  run r_object_member_sorted = init.then(setOut(sort2(Rk0, Rk0))).expect(emittedObjectMembers(unsortedObject) == sortedObject)
  run r_object_member_not_construction = init.then(setOut(sort2(Rk0, Rk0))).expect(emittedObjectMembers(unsortedObject) != unsortedObject)
  run r_variant_tag_first = init.then(setOut(sort2(Rk0, Rk0))).expect(variantOut.first == TagField)
  run r_list_form = init.then(setOut(sort2(Rk0, Rk0))).expect(and { writable(KListV), emitForm(KListV) == FList })
  run r_tuple_form = init.then(setOut(sort2(Rk0, Rk0))).expect(and { writable(KTupleV), emitForm(KTupleV) == FTup })
  run r_entry_sorted = init.then(setOut(sort2(Rk0, Rk0))).expect(entryLe(sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }).first, sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }).second))
  run r_carried_regions = init.then(setOut(sort2(Rk0, Rk0))).expect(and { CarriedRegions.size() == 3, CarriedRegions.forall(r => carriedUnchanged(r)) })
  run r_nil_absent = init.then(setOut(sort2(Rk0, Rk0))).expect(and { not(memberEmitted(MNil)), memberEmitted(MJsonNull) })
  run r_unit_writes_back = init.then(setOut(sort2(Rk0, Rk0))).expect(and { writable(KUnitV), emitForm(KUnitV) == FUnit })
  run r_roundtrip = init.then(setOut(sort2(Rk0, Rk0))).expect(rewrite({ form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 }) == { form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 })
  run r_canonical_bytes = init.then(setEmit({ form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 })).expect(canonicalEmission(state.emit.ws, state.emit.esc, state.emit.enc))
  run r_padding_refused = init.then(setEmit({ form: FBigInt, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 })).expect(not(canonicalEmission(WsInsignificant, EscMinimal, EncUtf8)))
  run r_extra_escape_refused = init.then(setEmit({ form: FStr, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 })).expect(not(canonicalEmission(WsNone, EscExtra, EncUtf8)))
  run r_ascii_escapes_refused = init.then(setEmit({ form: FSet, canonicalText: true, ws: WsNone, esc: EscMinimal, enc: EncUtf8 })).expect(not(canonicalEmission(WsNone, EscMinimal, EncAsciiEscapes)))
  run r_bad_utf8_refused = init.then(setOut(sort2(Rk0, Rk0))).expect(not(writable(KBadUtf8StringV)))
  run r_map_bad_entry_refused = init.then(setOut(sort2(Rk0, Rk0))).expect(not(writable(KMapBadEntryV)))
  run r_unserializable_bad_text_refused = init.then(setOut(sort2(Rk0, Rk0))).expect(not(writable(KUnserializableBadTextV)))
  run r_write_refusal_kinds = init.then(setOut(sort2(Rk0, Rk0))).expect(and { writeRefusalOf(KIntNonCanonical, true).kind == WNonCanonicalText, writeRefusalOf(KBadUtf8StringV, true).kind == WUnencodableType, writeRefusalOf(KMapBadEntryV, true).kind == WMapShape, writeRefusalOf(KUnserializableBadTextV, true).kind == WUnserializableShape })
  run r_write_refusal_no_offset = init.then(setOut(sort2(Rk0, Rk0))).expect(and { writeRefusalOf(KIntNonCanonical, true).hasOffset == false, writeRefusalOf(KIntNonCanonical, false).hasOffset == false })
  run r_write_refusal_path = init.then(setOut(sort2(Rk0, Rk0))).expect(and { writeRefusalOf(KIntNonCanonical, true).hasPath, not(writeRefusalOf(KIntNonCanonical, false).hasPath) })
  run r_bare_number_write_refusal = init.then(setOut(sort2(Rk0, Rk0))).expect(and { not(writable(KBareNumberV)), writeRefusalOf(KBareNumberV, true).kind == WBareNumber, writeRefusalOf(KBareNumberV, true).hasOffset == false })
  // The region-relative rule's two directions: the same bare number is
  // writable in the carried regions and refused at a value position.
  run r_bare_number_in_carried_region = init.then(setOut(sort2(Rk0, Rk0))).expect(CarriedRegions.forall(r => writableValue(KBareNumberV, r)))
  run r_bare_number_at_value_position = init.then(setOut(sort2(Rk0, Rk0))).expect(not(writableValue(KBareNumberV, ValuePosition)))
  // The accepted-write return's two directions: the bytes come back and no
  // wrapper key rides on the return.
  run r_ok_return_bytes = init.then(setOut(sort2(Rk0, Rk0))).expect(acceptedReturnOf(EPWrite, state.emit).bytes == state.emit)
  run r_ok_return_no_wrapper = init.then(setOut(sort2(Rk0, Rk0))).expect(and { acceptedReturnOf(EPWrite, state.emit).keys == Set(), acceptedReturnOf(EPWriteValue, state.emit).keys == Set() })
  // The write refusal's class allocation: the classed kind reports class
  // 10 and the class-free kind reports no class.
  run r_write_refusal_classed = init.then(setOut(sort2(Rk0, Rk0))).expect(classOf(writeRefusalOf(KBareNumberV, true).kind) == C10)
  run r_write_refusal_class_free = init.then(setOut(sort2(Rk0, Rk0))).expect(classOf(writeRefusalOf(KIntNonCanonical, true).kind) == NoClass)
}
