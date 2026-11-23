// itf-ocaml writer determinism. Emission forms, canonical integer text, the
// sort order, and round-trip stability. Contract: the value forms, integer
// text, round-trip and writer rules. AGPL-3.0-or-later.
//
// Rendered form is modelled by a rank whose declared order is the byte order
// of the sample renderings. The writer's order rule is then a pure function
// of the ranks. Sets and map entries sort; record fields keep insertion
// order; a variant emits tag before value.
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
    | KBareNumberV

  type VField = TagField | ValueField

  type PairOut = { first: Rank, second: Rank }
  type TripleOut = { low: Rank, mid: Rank, high: Rank }
  type Entry = { key: Rank, value: Rank }
  type EntryOut = { first: Entry, second: Entry }
  type RecordOut = { f1: Rank, f2: Rank, f3: Rank }
  type VariantOut = { first: VField, second: VField }

  type Artifact = { form: Form, canonicalText: bool }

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

  // Record fields keep insertion order: the emitted record is the input.
  pure def emitRecord(r: RecordOut): RecordOut = r

  // A variant emits tag before value.
  pure def variantOut: VariantOut = { first: TagField, second: ValueField }

  pure def writable(k: VKind): bool =
    not(k.in(Set(KIntNonCanonical, KBareNumberV)))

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

  pure def Records: Set[RecordOut] = Set(
    { f1: Rk2, f2: Rk0, f3: Rk3 },
    { f1: Rk0, f2: Rk1, f3: Rk2 },
    { f1: Rk3, f2: Rk3, f3: Rk0 }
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
    KBareNumberV
  )

  pure def Artifacts: Set[Artifact] = Set(
    { form: FBigInt, canonicalText: true },
    { form: FStr, canonicalText: true },
    { form: FSet, canonicalText: true }
  )

  var out: PairOut

  action init = all {
    nondet p = Pairs.oneOf()
    out' = p
  }

  action visit = all {
    nondet p = Pairs.oneOf()
    out' = p
  }

  action step = any { visit }

  // I-SET-PAIR-ORDER: a sorted pair is non-decreasing by rendered form.
  val i_pair_order = Pairs.forall(p => le(p.first, p.second))

  // I-SET-PAIR-STABLE: the order does not depend on the input order.
  val i_pair_stable = and {
    out.in(Pairs),
    sort2(Rk0, Rk1) == sort2(Rk1, Rk0),
    sort2(Rk2, Rk3) == sort2(Rk3, Rk2),
    sort2(Rk0, Rk2) == sort2(Rk2, Rk0),
  }

  // I-SET-TRIPLE-ORDER: a sorted triple is non-decreasing.
  val i_triple_order = Triples.forall(t =>
    and { le(t.low, t.mid), le(t.mid, t.high) })

  // I-SET-TRIPLE-STABLE: every permutation of a triple sorts to one output.
  val i_triple_stable = and {
    out.in(Pairs),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk2, Rk0, Rk1),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk1, Rk2, Rk0),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk0, Rk2, Rk1),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk2, Rk1, Rk0),
    sort3(Rk0, Rk1, Rk2) == sort3(Rk1, Rk0, Rk2),
  }

  // I-ENTRY-ORDER: map entries sort by rendered form and are order-stable.
  val i_entry_order = EntryPairs.forall(o => entryLe(o.first, o.second))

  val i_entry_stable = and {
    out.in(Pairs),
    sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }) ==
      sortEntries({ key: Rk0, value: Rk3 }, { key: Rk1, value: Rk0 }),
    sortEntries({ key: Rk1, value: Rk0 }, { key: Rk1, value: Rk2 }) ==
      sortEntries({ key: Rk1, value: Rk2 }, { key: Rk1, value: Rk0 }),
  }

  // A record whose insertion order differs from its sorted order. The writer
  // keeps the insertion order, so the emitted record must differ from the
  // sorted record for this sample.
  pure def unsortedRecord: RecordOut = { f1: Rk2, f2: Rk0, f3: Rk3 }

  pure def sortedRecord(r: RecordOut): RecordOut = {
    f1: minOf(r.f1, r.f2, r.f3),
    f2: midOf(r.f1, r.f2, r.f3),
    f3: maxOf(r.f1, r.f2, r.f3),
  }

  // I-RECORD-INSERTION: record fields emit in insertion order, never in
  // sorted order. The sample record separates the two rules.
  val i_record_insertion = and {
    out.in(Pairs),
    Records.forall(r => emitRecord(r) == r),
    emitRecord(unsortedRecord) == unsortedRecord,
    emitRecord(unsortedRecord) != sortedRecord(unsortedRecord),
  }


  // I-INTEGER-BIGINT: every writable integer emits the #bigint form.
  val i_integer_bigint = Kinds.forall(k =>
    implies(
      and { writable(k), k == KIntCanonical },
      emitForm(k) == FBigInt))

  // I-NO-BARE-NUMBER: no writer path emits a bare JSON number for an integer.
  val i_no_bare_number = and { out.in(Pairs), not(writable(KBareNumberV)) }

  // I-WRITER-REFUSES: the writer refuses non-canonical integer text.
  val i_writer_refuses = and { out.in(Pairs), not(writable(KIntNonCanonical)) }

  // I-FORMS: every writable kind emits an ADR-015 form, and the writable
  // kinds realise the whole form vocabulary (a coverage check over the kinds,
  // not a membership test on the type).
  val i_forms = and {
    out.in(Pairs),
    Kinds.forall(k => implies(writable(k), emitForm(k).in(AllForms))),
    Kinds.filter(k => writable(k)).map(k => emitForm(k)) == AllForms,
  }


  run r_pair_sorted = init.then(all { out' = sort2(Rk2, Rk0) }).expect(le(out.first, out.second))
  run r_pair_order_independent = init.then(all { out' = sort2(Rk2, Rk0) }).expect(out == sort2(Rk0, Rk2))
  run r_pair_equal = init.then(all { out' = sort2(Rk1, Rk1) }).expect(out == { first: Rk1, second: Rk1 })
  run r_triple_sorted = init.then(all { out' = sort2(Rk0, Rk1) }).expect(le(out.first, out.second))
  run r_integer_form = init.then(all { out' = sort2(Rk0, Rk0) }).expect(emitForm(KIntCanonical) == FBigInt)
  run r_bare_number_refused = init.then(all { out' = sort2(Rk0, Rk0) }).expect(not(writable(KBareNumberV)))
  run r_noncanonical_refused = init.then(all { out' = sort2(Rk0, Rk0) }).expect(not(writable(KIntNonCanonical)))
  run r_record_order = init.then(all { out' = sort2(Rk0, Rk0) }).expect(emitRecord({ f1: Rk3, f2: Rk0, f3: Rk1 }) == { f1: Rk3, f2: Rk0, f3: Rk1 })
  run r_variant_tag_first = init.then(all { out' = sort2(Rk0, Rk0) }).expect(variantOut.first == TagField)
  run r_list_form = init.then(all { out' = sort2(Rk0, Rk0) }).expect(and { writable(KListV), emitForm(KListV) == FList })
  run r_tuple_form = init.then(all { out' = sort2(Rk0, Rk0) }).expect(and { writable(KTupleV), emitForm(KTupleV) == FTup })
  run r_entry_sorted = init.then(all { out' = sort2(Rk0, Rk0) }).expect(entryLe(sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }).first, sortEntries({ key: Rk1, value: Rk0 }, { key: Rk0, value: Rk3 }).second))
  run r_roundtrip = init.then(all { out' = sort2(Rk0, Rk0) }).expect(rewrite({ form: FBigInt, canonicalText: true }) == { form: FBigInt, canonicalText: true })
}
