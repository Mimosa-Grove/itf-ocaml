// Family boundary. The {s,e,c} hand-off: ordered-record preservation, the
// shape-only structural malformation, the value-forms-first order and the
// type-blind consumer boundary. Contract: the boundary rules, the refusal
// classes and value identity. AGPL-3.0-or-later.
//
// The library is type-blind. It owns the structure, the grammar, the
// duplicate rule and the value forms. The consumer owns the declared type,
// the i64 bound, canonicalisation and the integer reading. This model
// carries the consumer side only to state what the library never computes:
// the library's own decision is a function of the shape case alone.
//
// The record value's order is carried explicitly: a record is an ordered
// field list the constructor builds, so "preserved in source order" is a
// predicate over that list and not a property a map representation can carry.
//
// Two path labels separate the locations the contract names. The value path
// is the node under test, `states/0/x`. The member path is a member of the
// shape, `states/0/x/s` or `states/0/x/c/0`. A refusal that the contract
// reports at the object path is modelled as the value path; a refusal at the
// member path is modelled as the member path.
module itfBoundary {

  type ShapeCase =
    | ValidShape
    | MalformedShape
    | NonDecimalMember
    | NonStringMemberValue
    | NonCanonicalMember
    | MissingKeyRecord
    | ExtraKeyRecord
    | NullInsideShape
    | NullValuePosition
    | HashBesideMember
    | ValueFormInsideShape
    | BothDefects

  type RefusalKind =
    | RKNone
    | RKStructural
    | RKNonDecimal
    | RKNullValue
    | RKHashForm
    | RKValueForm
    | RKAmbiguousRecord

  type LibForm = LRecord | LRefusal

  type LibPath = NoPath | ValuePath | MemberPath

  type Payload = NoPayload | TextPayload | ValuePayload

  // The consumer's declared type and reading. The library never reads them:
  // they exist here so the type-blindness property can fail if a library
  // outcome ever depends on them (the boundary clause).
  type DeclaredType = TInteger | TString | TRecord

  // The record value's representation: an ORDER-CARRYING field list. The
  // library preserves the `{s,e,c}` object as an ordered record with those
  // three fields in their source order (the boundary clause). A map representation cannot
  // carry field order, so the record value is not a map; the order lives in
  // this list, and the preservation sentence is a predicate over it.
  type FieldName = Fs | Fe | Fc

  type RecordValue = { fields: List[FieldName] }

  pure def preserveRecord(src: List[FieldName]): RecordValue = { fields: src }

  pure def canonicalSourceOrder: List[FieldName] = List(Fs, Fe, Fc)

  // A source order that differs from the canonical order: the row that
  // separates preservation from canonical re-ordering.
  pure def sourceOrderSample: List[FieldName] = List(Fc, Fs, Fe)

  type ShapeResult = {
    shape: ShapeCase,
    declaredType: DeclaredType,
    libForm: LibForm,
    libRefusal: RefusalKind,
    libPath: LibPath,
    textPreserved: bool,
    refusalPayload: Payload,
    sourceOrder: List[FieldName],
  }

  pure def Cases: Set[ShapeCase] = Set(
    ValidShape,
    MalformedShape,
    NonDecimalMember,
    NonStringMemberValue,
    NonCanonicalMember,
    MissingKeyRecord,
    ExtraKeyRecord,
    NullInsideShape,
    NullValuePosition,
    HashBesideMember,
    ValueFormInsideShape,
    BothDefects,
  )

  // The library's form decision. The exact three-key shape stays an ordered
  // record with its three fields in their source order on every accepted
  // case; the library never reads the object as an integer (the boundary clause).
  // A malformed member form, a non-decimal member text, a non-string member
  // value, a null inside the shape and a bare null at a value position are
  // refusals. A missing or extra key is not the shape and is a record
  // (forwarded). A forbidden value form inside s, e or c is a value-form
  // refusal (the value-form clause), and the value-form rules run first: the
  // structural refusal covers only a member that is a valid form but not a
  // `#bigint` object (the boundary clause).
  pure def libFormOf(c: ShapeCase): LibForm =
    if (
      c.in(Set(
        MalformedShape,
        NonDecimalMember,
        NonStringMemberValue,
        NullInsideShape,
        NullValuePosition,
        HashBesideMember,
        ValueFormInsideShape,
        BothDefects,
      ))
    ) LRefusal
    else LRecord

  // The member text checks precede the structural verdict (the boundary clause,
  // "Non-decimal member text is never structural malformation"). A shape
  // that carries both a member whose text leaves the grammar and a
  // structurally malformed member therefore refuses the non-decimal kind at
  // the text-defective member's path, and the structural refusal fires only
  // when no member text defect competes.
  pure def libRefusalOf(c: ShapeCase): RefusalKind =
    if (c.in(Set(NonDecimalMember, NonStringMemberValue, BothDefects)))
      RKNonDecimal
    else if (c == MalformedShape) RKStructural
    else if (c == NullInsideShape or c == NullValuePosition) RKNullValue
    else if (c == HashBesideMember) RKHashForm
    else if (c == ValueFormInsideShape) RKValueForm
    else RKNone

  // A structural refusal is reported at the value path. The grammar
  // refusals, the hash-discipline refusal, a forbidden value form inside the
  // shape and a null inside the shape are reported at the member path,
  // `states/0/x/s` or `states/0/x/c/0`. A bare null is reported at the value
  // path, because the refused node is the value itself.
  pure def libPathOf(c: ShapeCase): LibPath =
    if (
      c.in(Set(
        MalformedShape,
        NullValuePosition,
      ))
    ) ValuePath
    else if (
      c.in(Set(
        NonDecimalMember,
        NonStringMemberValue,
        NullInsideShape,
        HashBesideMember,
        ValueFormInsideShape,
        BothDefects,
      ))
    ) MemberPath
    else NoPath

  // The library preserves the value on every accepted case: member text is
  // kept verbatim, sign, exponent and chunks alike, and the library applies
  // no canonicality check inside the shape (the integer-text rule).
  pure def preservesText(c: ShapeCase): bool = libFormOf(c) != LRefusal

  // The refusal carries the raw value with it (the refusal-model clause): the offending
  // text for a grammar refusal, and the non-string value itself where a
  // `#bigint` member carries no text to match. Accepted cases and refusals
  // outside that rule carry no payload.
  pure def payloadOf(c: ShapeCase): Payload =
    if (c.in(Set(NonDecimalMember, BothDefects))) TextPayload
    else if (c == NonStringMemberValue) ValuePayload
    else NoPayload

  // The consumer's own reading of an accepted shape: canonicalise the member
  // text, apply the declared type's i64 bound and read the integer. The
  // library never computes this function - it exists in the model only so
  // the boundary property can state the split (the boundary clause).
  pure def consumerReading(c: ShapeCase, t: DeclaredType): bool =
    c == ValidShape and t == TInteger

  pure def mk(c: ShapeCase, t: DeclaredType): ShapeResult = {
    shape: c,
    declaredType: t,
    libForm: libFormOf(c),
    libRefusal: libRefusalOf(c),
    libPath: libPathOf(c),
    textPreserved: preservesText(c),
    refusalPayload: payloadOf(c),
    sourceOrder: canonicalSourceOrder,
  }

  // The same shape read from a non-canonical source order. The source order
  // never changes the library's decision; it is what the record value
  // preserves (the boundary clause).
  pure def mkOrdered(c: ShapeCase, t: DeclaredType, src: List[FieldName]): ShapeResult =
    (mk(c, t)).with("sourceOrder", src)

  pure def Types: Set[DeclaredType] = Set(TInteger, TString, TRecord)

  // The pool: every shape case at every declared type, plus one accepted row
  // read from a non-canonical source order. The cross product is the point -
  // the type-blindness property reads it; the ordered row is the point of the
  // source-order property.
  pure def Pool: Set[ShapeResult] = Cases.fold(
    Set(),
    (acc, c) => acc.union(Types.map(t => mk(c, t)))
  ).union(Set(mkOrdered(ValidShape, TInteger, sourceOrderSample)))

  type ConstructCase = CIOk | CIVariantClaimed | CIUnitClaimed
  type BoundaryState = { current: ShapeResult, construct: ConstructCase }

  pure def boundaryState(r: ShapeResult, c: ConstructCase): BoundaryState =
    { current: r, construct: c }

  var state: BoundaryState

  action init = all {
    nondet r = Pool.oneOf()
    nondet c = ConstructCases.oneOf()
    all { state' = boundaryState(r, c) }
  }

  action visit = all {
    nondet r = Pool.oneOf()
    nondet c = ConstructCases.oneOf()
    all { state' = boundaryState(r, c) }
  }

  action step = any { visit, setShape(mk(ValidShape, TInteger)), setConstruct(CIOk) }

  // I-RECORD-PRESERVED: the exact three-key shape stays an ordered record on
  // every accepted case, never an integer, and its member text is kept
  // verbatim. A grammatically valid non-canonical member text is accepted
  // and preserved, so the model distinguishes preservation from
  // normalisation.
  val i_record_preserved = and {
    implies(
      state.current.libForm == LRecord,
      and { state.current.textPreserved, state.current.libRefusal == RKNone }),
    Pool.forall(r =>
      implies(
        r.libForm == LRecord,
        and { r.textPreserved, r.libRefusal == RKNone })),
    Pool.forall(r =>
      implies(
        r.shape == NonCanonicalMember,
        and { r.libForm == LRecord, r.textPreserved })),
    Pool.exists(r =>
      and { r.shape == NonCanonicalMember, r.libForm == LRecord }),
  }

  // I-SOURCE-ORDER: the `{s,e,c}` object is preserved as an ordered record
  // whose field list is the source order (the boundary clause). The execution states
  // the rule over the order-carrying structure: the preserved field list is
  // the source list unchanged, and two records with the same three fields in
  // different orders are different values - which a set- or map-backed
  // representation would collapse.
  val i_source_order = and {
    preserveRecord(canonicalSourceOrder).fields == canonicalSourceOrder,
    preserveRecord(sourceOrderSample).fields == sourceOrderSample,
    preserveRecord(sourceOrderSample) != preserveRecord(canonicalSourceOrder),
    implies(
      state.current.libForm == LRecord,
      preserveRecord(state.current.sourceOrder).fields == state.current.sourceOrder),
    Pool.forall(r =>
      implies(
        r.libForm == LRecord,
        preserveRecord(r.sourceOrder).fields == r.sourceOrder)),
    Pool.exists(r => r.sourceOrder != canonicalSourceOrder),
  }

  // I-STRUCTURAL: a member that is a valid form but not a `#bigint` object
  // is the shape-only structural refusal, class-free (the boundary rule). A wrong member type, a `#bigint` member that lacks its key and a
  // `c` member that is not an array of `#bigint` objects are its rows. The
  // refusal is reported at the value path.
  val i_structural = Pool.forall(r =>
    implies(
      r.shape == MalformedShape,
      and {
        r.libForm == LRefusal,
        r.libRefusal == RKStructural,
        r.libPath == ValuePath,
        r.refusalPayload == NoPayload,
      }))

  // I-TEXT-BEFORE-STRUCTURAL: when one `{s,e,c}` shape carries both a
  // defective member text and a structurally malformed member, the text
  // check refuses first (the boundary clause: the structural refusal "covers only a
  // member that is a valid form but not a `#bigint` object"; the carried
  // the family sentence states it once as "Non-decimal member text is never
  // structural malformation"). The text defect selects the non-decimal kind
  // at the member path, and the structural verdict fires only when no member
  // text defect competes.
  val i_text_before_structural = and {
    implies(
      state.current.shape == BothDefects,
      and {
        state.current.libRefusal == RKNonDecimal,
        state.current.libPath == MemberPath,
        state.current.refusalPayload == TextPayload,
      }),
    Pool.forall(r =>
      implies(
        r.shape == BothDefects,
        and {
          r.libForm == LRefusal,
          r.libRefusal == RKNonDecimal,
          r.libPath == MemberPath,
          r.refusalPayload == TextPayload,
        })),
    Pool.forall(r =>
      implies(
        r.shape == MalformedShape,
        r.libRefusal == RKStructural)),
    Pool.exists(r => r.shape == BothDefects),
    Pool.exists(r =>
      and {
        r.shape == MalformedShape,
        r.libRefusal != libRefusalOf(BothDefects),
      }),
  }

  // I-NON-DECIMAL-MEMBER: a `#bigint` member whose value is not a JSON
  // string, and a `#bigint` member whose text leaves the grammar, are the
  // non-decimal integer text refusal at that member path (the boundary rule). Both carry a payload: the value where there is no text, the
  // text where there is.
  val i_non_decimal_member = and {
    implies(
      state.current.shape.in(Set(NonDecimalMember, NonStringMemberValue)),
      and { state.current.libRefusal == RKNonDecimal, state.current.libPath == MemberPath }),
    Pool.forall(r =>
      implies(
        r.shape == NonDecimalMember,
        and {
          r.libRefusal == RKNonDecimal,
          r.libPath == MemberPath,
          r.refusalPayload == TextPayload,
        })),
    Pool.forall(r =>
      implies(
        r.shape == NonStringMemberValue,
        and {
          r.libRefusal == RKNonDecimal,
          r.libPath == MemberPath,
          r.refusalPayload == ValuePayload,
        })),
  }

  // I-NULL-INSIDE: a null inside s, e or c is refused at the member path;
  // a bare null at a value position is refused at the value path. Both are
  // the class-free `null value` refusal (the value-form clause).
  val i_null = and {
    implies(
      state.current.libRefusal == RKNullValue,
      and { state.current.libForm == LRefusal, state.current.libPath != NoPath }),
    Pool.forall(r =>
      implies(
        r.shape == NullInsideShape,
        and { r.libRefusal == RKNullValue, r.libPath == MemberPath })),
    Pool.forall(r =>
      implies(
        r.shape == NullValuePosition,
        and { r.libRefusal == RKNullValue, r.libPath == ValuePath })),
  }

  // I-HASH-OVERLAP: the value-form rules run before the member-form check,
  // so `s = {"#bigint":"1","x":2}` is the hash-shape refusal at the member
  // path, not the structural refusal (the value-form clause and the boundary clause).
  val i_hash_overlap = Pool.forall(r =>
    implies(
      r.shape == HashBesideMember,
      and {
        r.libRefusal == RKHashForm,
        r.libPath == MemberPath,
      }))

  // I-VALUE-FORM-INSIDE: a forbidden value form inside s, e or c draws the
  // value-form refusal at the member path, before the member-form check
  // (the value-form clause). `c = [1]` is the row at `states/0/x/c/0`.
  val i_value_form_inside = Pool.forall(r =>
    implies(
      r.shape == ValueFormInsideShape,
      and {
        r.libForm == LRefusal,
        r.libRefusal == RKValueForm,
        r.libPath == MemberPath,
      }))

  // I-MISSING-KEY: an object with fewer than the three keys is not the
  // shape; the library forwards it as a record.
  val i_missing_key = Pool.forall(r =>
    implies(
      r.shape == MissingKeyRecord,
      and { r.libForm == LRecord, r.textPreserved }))

  // I-EXTRA-KEY: an object with the three keys plus another member is not
  // the shape; it is a record and is forwarded.
  val i_extra_key = Pool.forall(r =>
    implies(
      r.shape == ExtraKeyRecord,
      and { r.libForm == LRecord, r.textPreserved }))

  // I-REFUSAL-PAYLOAD: an accepted read carries no payload, and both payload
  // kinds have a producing row, so the rule has a witness (the refusal-model clause).
  val i_refusal_payload = and {
    implies(state.current.libForm == LRecord, state.current.refusalPayload == NoPayload),
    Pool.forall(r => implies(r.libForm == LRecord, r.refusalPayload == NoPayload)),
    Pool.exists(r => r.refusalPayload == TextPayload),
    Pool.exists(r => r.refusalPayload == ValuePayload),
  }

  // I-REFUSAL-ROWS: every refusal row of this file is a refusal case, not an
  // accepted one. The class facts of this file's rows live in the modules
  // that model them: the structural, null and non-decimal rows are class-free
  // (the refusal-model clause, the no-class rule), while the hash-form row is class 9 and the
  // value-form rows are class 10 in the family allocation
  // (`value_forms.qnt` i_hash_class and i_shape_class pin those numbers).
  val i_refusal_rows = Pool.forall(r =>
    implies(r.libRefusal != RKNone, r.libForm == LRefusal))

  // I-TYPE-BLIND: the library's outcome is a function of the shape case
  // alone. Two reads of the same shape under different declared types get
  // the same form, the same refusal and the same path; the consumer's
  // reading differs and the library's does not. This is the boundary
  // sentence of the boundary clause as a checkable property.
  val i_type_blind = and {
    and {
      libFormOf(state.current.shape) == state.current.libForm,
      libRefusalOf(state.current.shape) == state.current.libRefusal,
      libPathOf(state.current.shape) == state.current.libPath,
    },
    Pool.forall(r =>
      and {
        libFormOf(r.shape) == r.libForm,
        libRefusalOf(r.shape) == r.libRefusal,
        libPathOf(r.shape) == r.libPath,
      }),
    Pool.forall(r =>
      implies(
        and { r.shape == ValidShape, r.declaredType != TInteger },
        not(consumerReading(r.shape, r.declaredType)))),
    Pool.exists(r =>
      and { r.shape == ValidShape, r.declaredType == TInteger }),
  }

  // I-CONSUMER-OWNS: the consumer's reading is total over accepted shapes
  // and the library's refusals never consult it: no refusal row names a
  // declared type, and every refusal case refuses at every declared type.
  val i_consumer_owns = Pool.forall(r =>
    implies(
      r.libRefusal != RKNone,
      Types.forall(t => libRefusalOf(r.shape) == r.libRefusal)))

  // The record constructor's claim (the boundary clause and C-4): the record
  // constructor refuses exactly the member sets the unit and variant
  // constructors claim - the exact `tag`/`value` pair with a string tag and
  // the exact `{"tag":"UNIT"}` object - as the `ambiguous record shape`
  // refusal. The decode of the same shapes yields the variant and unit forms
  // (`value_forms.qnt` formOf); this is the constructor-side fact. The
  // refusal is class-free (the refusal-model clause).
  pure def ConstructCases: Set[ConstructCase] =
    Set(CIOk, CIVariantClaimed, CIUnitClaimed)

  pure def recordConstructRefusal(c: ConstructCase): RefusalKind =
    if (c == CIOk) RKNone else RKAmbiguousRecord

  val i_ambiguous_record = and {
    implies(
      recordConstructRefusal(state.construct) == RKAmbiguousRecord,
      state.construct != CIOk),
    recordConstructRefusal(CIVariantClaimed) == RKAmbiguousRecord,
    recordConstructRefusal(CIUnitClaimed) == RKAmbiguousRecord,
    recordConstructRefusal(CIOk) == RKNone,
  }

  // The run-step helpers assign every state variable, so the effect of
  // `then(init, ...)` matches init's update set (the QNT000 rule). The
  // unvaried variable sits at the neutral case the expect does not read.
  action setShape(r: ShapeResult): bool = all {
    state' = boundaryState(r, CIOk),
  }

  action setConstruct(c: ConstructCase): bool = all {
    state' = boundaryState(mk(ValidShape, TInteger), c),
  }

  // Contract runs: each pins one documented cell.
  run r_valid_record = init.then(setShape(mk(ValidShape, TInteger))).expect(and { state.current.libForm == LRecord, state.current.textPreserved })
  run r_valid_int_read = init.then(setShape(mk(ValidShape, TInteger))).expect(consumerReading(state.current.shape, state.current.declaredType))
  run r_valid_other_type = init.then(setShape(mk(ValidShape, TString))).expect(and { state.current.libForm == LRecord, not(consumerReading(state.current.shape, state.current.declaredType)) })
  run r_malformed = init.then(setShape(mk(MalformedShape, TInteger))).expect(and { state.current.libRefusal == RKStructural, state.current.libPath == ValuePath })
  run r_malformed_type_blind = init.then(setShape(mk(MalformedShape, TRecord))).expect(state.current.libRefusal == RKStructural)
  run r_non_decimal_member = init.then(setShape(mk(NonDecimalMember, TInteger))).expect(and { state.current.libRefusal == RKNonDecimal, state.current.libPath == MemberPath, state.current.refusalPayload == TextPayload })
  run r_non_string_member_value = init.then(setShape(mk(NonStringMemberValue, TInteger))).expect(and { state.current.libRefusal == RKNonDecimal, state.current.libPath == MemberPath, state.current.refusalPayload == ValuePayload })
  run r_non_canonical_member_read = init.then(setShape(mk(NonCanonicalMember, TInteger))).expect(and { state.current.libForm == LRecord, state.current.textPreserved })
  run r_null_inside = init.then(setShape(mk(NullInsideShape, TInteger))).expect(and { state.current.libRefusal == RKNullValue, state.current.libPath == MemberPath })
  run r_null_value = init.then(setShape(mk(NullValuePosition, TInteger))).expect(and { state.current.libRefusal == RKNullValue, state.current.libPath == ValuePath })
  run r_hash_overlap = init.then(setShape(mk(HashBesideMember, TInteger))).expect(and { state.current.libRefusal == RKHashForm, state.current.libPath == MemberPath })
  run r_value_form_inside = init.then(setShape(mk(ValueFormInsideShape, TInteger))).expect(and { state.current.libRefusal == RKValueForm, state.current.libPath == MemberPath })
  run r_both_defects_text_first = init.then(setShape(mk(BothDefects, TInteger))).expect(and { state.current.libRefusal == RKNonDecimal, state.current.libPath == MemberPath, state.current.refusalPayload == TextPayload })
  run r_both_defects_not_structural = init.then(setShape(mk(BothDefects, TInteger))).expect(state.current.libRefusal != RKStructural)
  run r_missing_key_record = init.then(setShape(mk(MissingKeyRecord, TInteger))).expect(state.current.libForm == LRecord)
  run r_extra_key_record = init.then(setShape(mk(ExtraKeyRecord, TString))).expect(state.current.libForm == LRecord)
  run r_variant_claim_refused = init.then(setConstruct(CIVariantClaimed)).expect(recordConstructRefusal(state.construct) == RKAmbiguousRecord)
  run r_unit_claim_refused = init.then(setConstruct(CIUnitClaimed)).expect(recordConstructRefusal(state.construct) == RKAmbiguousRecord)
  run r_plain_record_constructs = init.then(setConstruct(CIOk)).expect(recordConstructRefusal(state.construct) == RKNone)
  run r_source_order_preserved = init.then(setShape(mkOrdered(ValidShape, TInteger, sourceOrderSample))).expect(preserveRecord(state.current.sourceOrder).fields == sourceOrderSample)
  run r_source_order_not_canonical = init.then(setShape(mkOrdered(ValidShape, TInteger, sourceOrderSample))).expect(preserveRecord(state.current.sourceOrder) != preserveRecord(canonicalSourceOrder))
}
