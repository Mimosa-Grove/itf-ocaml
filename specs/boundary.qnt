// itf-ocaml boundary with the anchor consumer. The hand-off between the
// library and the anchor at the {s,e,c} shape: ordered-record preservation,
// structural versus grammar refusals, the refusal path, and the per-position
// classes the anchor's integration reports.
// Contract: the value forms, integer text, the anchor boundary and the class
// allocation. AGPL-3.0-or-later.
//
// The library is type-blind. This model carries the declared type only to
// state the anchor's integration outcome, which the library itself never
// computes. The library's own decision is a function of the shape case alone.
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
    | MalformedVariant
    | StandaloneNonCanonical
    | StandaloneNonDecimal
    | HashBesideMember
    | ValueFormInsideShape
    | UnitObject

  type Position =
    | PInt
    | PStr
    | PListInt
    | PTupleInt
    | PVariant
    | PRecordReject
    | PRecordAccept
    | PUnitType

  type RefusalKind =
    | RKNone
    | RKStructural
    | RKNonDecimal
    | RKNonCanonical
    | RKNullValue
    | RKHashForm
    | RKValueForm

  type LibForm = LRecord | LUnit | LRefusal

  type LibPath = NoPath | ValuePath | MemberPath

  type Payload = NoPayload | TextPayload | ValuePayload

  type ClassNo = C9 | C10 | C12 | C13 | C16 | NoClass

  type ShapeResult = {
    shape: ShapeCase,
    position: Position,
    libForm: LibForm,
    libRefusal: RefusalKind,
    libPath: LibPath,
    textPreserved: bool,
    refusalPayload: Payload,
    anchorClass: ClassNo,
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
    MalformedVariant,
    StandaloneNonCanonical,
    StandaloneNonDecimal,
    HashBesideMember,
    ValueFormInsideShape,
    UnitObject
  )

  // The positions the pool states in full. The unit-type position is stated
  // only for the unit object, the one position where the anchor accepts it, so
  // it is outside this set and no other case claims a row there.
  pure def Positions: Set[Position] = Set(
    PInt,
    PStr,
    PListInt,
    PTupleInt,
    PVariant,
    PRecordReject,
    PRecordAccept
  )

  // The library's form decision. The exact three-key shape stays an ordered
  // record on every accepted case; a malformed member form, a non-decimal
  // text, a non-string member value, a null inside the shape and a bare null
  // at a value position are refusals. A missing or extra key is not the
  // shape and is a record (forwarded). The exact two-key `tag`/`value` object
  // whose `tag` is not a JSON string stays a record with an ordered field
  // list. The exact one-key unit object reads as the unit
  // constructor. A forbidden value form inside s, e or c is a value-form
  // refusal.
  pure def libFormOf(c: ShapeCase): LibForm =
    if (c == UnitObject) LUnit
    else if (
      c.in(Set(
        MalformedShape,
        NonDecimalMember,
        NonStringMemberValue,
        NullInsideShape,
        NullValuePosition,
        StandaloneNonCanonical,
        StandaloneNonDecimal,
        HashBesideMember,
        ValueFormInsideShape
      ))
    ) LRefusal
    else LRecord

  pure def libRefusalOf(c: ShapeCase): RefusalKind =
    if (c == MalformedShape) RKStructural
    else if (c.in(Set(NonDecimalMember, NonStringMemberValue, StandaloneNonDecimal))) RKNonDecimal
    else if (c == StandaloneNonCanonical) RKNonCanonical
    else if (c.in(Set(NullInsideShape, NullValuePosition))) RKNullValue
    else if (c == HashBesideMember) RKHashForm
    else if (c == ValueFormInsideShape) RKValueForm
    else RKNone

  // A structural refusal is reported at the value path. The grammar refusals,
  // the hash-discipline refusal, a forbidden value form inside the shape and
  // a null inside the shape are reported at the member path, `states/0/x/s`
  // or `states/0/x/c/0`. A bare null, a standalone non-canonical text and a
  // standalone non-decimal text are reported at the value path, because the
  // refused node is the value itself.
  pure def libPathOf(c: ShapeCase): LibPath =
    if (
      c.in(Set(
        MalformedShape,
        NullValuePosition,
        StandaloneNonCanonical,
        StandaloneNonDecimal
      ))
    ) ValuePath
    else if (
      c.in(Set(
        NonDecimalMember,
        NonStringMemberValue,
        NullInsideShape,
        HashBesideMember,
        ValueFormInsideShape
      ))
    ) MemberPath
    else NoPath

  // The library preserves the value on every accepted case: member text is
  // kept verbatim and performs no {s,e,c} normalisation, and the unit object
  // is written back as it was read.
  pure def preservesText(c: ShapeCase): bool = libFormOf(c) != LRefusal

  // The refusal carries the raw value with it: the offending
  // text for a grammar or canonicality refusal, and the non-string value
  // itself where a `#bigint` member carries no text to match. Accepted cases
  // and refusals outside that rule carry no payload.
  pure def payloadOf(c: ShapeCase): Payload =
    if (c.in(Set(NonDecimalMember, StandaloneNonDecimal, StandaloneNonCanonical))) TextPayload
    else if (c == NonStringMemberValue) ValuePayload
    else NoPayload

  // The anchor's type-versus-declaration check: a value that does not match
  // the declared type is class 13. A record-typed position whose fields
  // accept the value draws no class.
  pure def typeCheckClass(p: Position): ClassNo =
    if (p == PRecordAccept) NoClass else C13

  // The anchor's integration class by position.
  //
  // - A non-decimal member text and a non-string member value are the named
  //   grammar refusal; the anchor's structural pass reports class 10 at the
  //   member path at every position.
  // - A standalone non-decimal text is the same grammar refusal at the value
  //   path, and the anchor's structural pass reports class 10 there as well.
  // - A forbidden value form inside s, e or c is the class 10 value-form
  //   refusal at the member path, before the member-form check.
  // - A null inside the shape is class 12 at the object path.
  // - A bare null is class 13 at the `int`, `str` and record positions the
  //   contract states. The pool states those positions only, so the model
  //   claims no row at the list, tuple or variant positions.
  // - A hash key beside another member is the class 9 value-form refusal at
  //   the member path, before the member-form check.
  // - A malformed shape at an `int` position is class 12; at a
  //   record-typed position whose fields accept it, class-free.
  // - A grammar-valid non-canonical member text at an `int` position is
  //   class 12; the record is accepted at a record-typed position whose
  //   fields accept it, and refused at class 13 at a record-typed position
  //   whose field set does not. At the `str`, list, tuple and variant
  //   positions the anchor at `aded58c` measures class 13 at `states/0/x`
  //   (probe rows `noncanon-member-at-str`, `-list`, `-tuple`, `-variant`).
  // - A standalone non-canonical text is class 12 at an `int` position and
  //   class 13 at every other position.
  // - The exact two-key `tag`/`value` object with a non-string tag is class
  //   10 at a variant position, class 13 at any other non-record position,
  //   and the class 16 record collision at a record-typed position.
  // - A structurally valid shape at an `int` position is read as an integer
  //   (no class); every other non-record position fails the type check.
  // - The exact one-key unit object is refused at class 13 at an `int`, `str`
  //   or non-empty tuple position and reports the class 16 record collision at
  //   a record-typed position. It is accepted at the
  //   unit-type position, the only position where the anchor takes it, and the
  //   anchor at `aded58c` measures no class there (probe row `unit-at-unit`).
  //   The pool states those positions only, so the model claims no row at the
  //   list or variant positions.
  pure def anchorClassOf(c: ShapeCase, p: Position): ClassNo =
    if (c.in(Set(NonDecimalMember, NonStringMemberValue, ValueFormInsideShape, StandaloneNonDecimal))) C10
    else if (c == HashBesideMember) C9
    else if (c.in(Set(NullInsideShape, NullValuePosition))) (if (c == NullInsideShape) C12 else C13)
    else if (c == ValidShape)
      (if (p == PInt) NoClass else typeCheckClass(p))
    else if (c == MalformedShape or c == NonCanonicalMember)
      (if (p == PInt) C12 else typeCheckClass(p))
    else if (c == StandaloneNonCanonical)
      (if (p == PInt) C12 else C13)
    else if (c == MalformedVariant)
      (if (p == PVariant) C10
       else if (p.in(Set(PRecordReject, PRecordAccept))) C16
       else C13)
    else if (c == UnitObject)
      (if (p.in(Set(PRecordReject, PRecordAccept))) C16
       else if (p == PUnitType) NoClass
       else C13)
    else typeCheckClass(p)

  pure def mk(c: ShapeCase, p: Position): ShapeResult = {
    shape: c,
    position: p,
    libForm: libFormOf(c),
    libRefusal: libRefusalOf(c),
    libPath: libPathOf(c),
    textPreserved: preservesText(c),
    refusalPayload: payloadOf(c),
    anchorClass: anchorClassOf(c, p),
  }

  // The positions each case is stated at. Sections 6.1 and 6.6 state the unit
  // object at `int`, `str`, non-empty tuple, unit-type and record positions and
  // the bare null at `int`, `str` and record positions. The list and variant
  // positions for the unit object and the list, tuple and variant positions for
  // the bare null are not stated, so the pool carries no row at them and the
  // model makes no class claim there. The two stated sets are named separately
  // so the domain check below reads them rather than this selector.
  pure def StatedUnit: Set[Position] = Set(PInt, PStr, PTupleInt, PUnitType, PRecordReject, PRecordAccept)

  pure def StatedNull: Set[Position] = Set(PInt, PStr, PRecordReject, PRecordAccept)

  pure def statedPositions(c: ShapeCase): Set[Position] =
    if (c == UnitObject) StatedUnit
    else if (c == NullValuePosition) StatedNull
    else Positions

  pure def forPositions(c: ShapeCase): Set[ShapeResult] = statedPositions(c).map(p => mk(c, p))

  pure def Pool: Set[ShapeResult] = Cases.fold(
    Set(),
    (acc, c) => acc.union(forPositions(c))
  )

  pure def AnchorClasses: Set[ClassNo] = Set(C9, C10, C12, C13, C16, NoClass)

  var current: ShapeResult

  action init = all {
    nondet r = Pool.oneOf()
    current' = r
  }

  action visit = all {
    nondet r = Pool.oneOf()
    current' = r
  }

  action step = any { visit }

  // I-RECORD-PRESERVED: the exact three-key shape stays an ordered record at
  // every accepted position, never an integer, and its member text is kept
  // verbatim. A grammatically valid non-canonical member text is accepted and
  // preserved, so the model distinguishes preservation from normalisation.
  val i_record_preserved = and {
    current.libForm != LRecord or (current.textPreserved and current.libRefusal == RKNone),
    Pool.forall(r =>
      implies(
        r.libForm == LRecord,
        and { r.textPreserved, r.libRefusal == RKNone })),
    Positions.exists(p =>
      and {
        mk(NonCanonicalMember, p).libForm == LRecord,
        mk(NonCanonicalMember, p).textPreserved,
      }),
  }

  // I-STRUCTURAL-INT: a malformed member form at an int position is the
  // library's class-free structural refusal and the anchor reports class 12.
  val i_structural_int = Pool.forall(r =>
    implies(
      and { r.shape == MalformedShape, r.position == PInt },
      and {
        r.libForm == LRefusal,
        r.libRefusal == RKStructural,
        r.anchorClass == C12,
      }))

  // I-STRUCTURAL-OTHER: at a non-int position the anchor's type check reports
  // class 13 for the same input. A record-typed position whose fields reject
  // the object is the same row: the anchor's type check states class 13 there,
  // and the pool carries that row.
  val i_structural_other = Pool.forall(r =>
    implies(
      and {
        r.shape == MalformedShape,
        r.position.in(Set(PStr, PListInt, PTupleInt, PVariant, PRecordReject)),
      },
      and {
        r.libRefusal == RKStructural,
        r.anchorClass == C13,
      }))

  // I-RECORD-ACCEPT: only a record-typed position whose fields accept the
  // object reports no class for the structural refusal.
  val i_record_accept = Pool.forall(r =>
    implies(
      and { r.shape == MalformedShape, r.position == PRecordAccept },
      and {
        r.libForm == LRefusal,
        r.libRefusal == RKStructural,
        r.anchorClass == NoClass,
      }))

  // I-GRAMMAR-CLASS: non-decimal member text is the separate grammar
  // refusal, reported at the member path, and the anchor reports the
  // baseline's class 10.
  val i_grammar_class = Pool.forall(r =>
    implies(
      r.shape == NonDecimalMember,
      and {
        r.libRefusal == RKNonDecimal,
        r.libPath == MemberPath,
        r.anchorClass == C10,
      }))

  // I-MEMBER-VALUE-TEXT: a `#bigint` member whose value is not a JSON string
  // carries no text, and it is the same grammar refusal at the member path.
  val i_member_value_text = Pool.forall(r =>
    implies(
      r.shape == NonStringMemberValue,
      and {
        r.libForm == LRefusal,
        r.libRefusal == RKNonDecimal,
        r.libPath == MemberPath,
        r.anchorClass == C10,
      }))

  // I-REFUSAL-PATH: the named refusals separate the two locations. A
  // structural refusal is reported at the value path; the grammar refusals,
  // the hash-discipline refusal and a null inside the shape are reported at
  // the member path.
  val i_refusal_path = Pool.forall(r =>
    and {
      implies(r.shape == MalformedShape, r.libPath == ValuePath),
      implies(
        r.shape.in(Set(NonDecimalMember, NonStringMemberValue, NullInsideShape, HashBesideMember, ValueFormInsideShape)),
        r.libPath == MemberPath),
      implies(
        r.shape.in(Set(NullValuePosition, StandaloneNonCanonical, StandaloneNonDecimal)),
        r.libPath == ValuePath),
    })

  // I-NONCANONICAL-INT: a grammar-valid non-canonical member text is
  // preserved by the library; the anchor's typed pass reports class 12 at an
  // int position.
  val i_noncanonical_int = Pool.forall(r =>
    implies(
      and { r.shape == NonCanonicalMember, r.position == PInt },
      and {
        r.libForm == LRecord,
        r.textPreserved,
        r.anchorClass == C12,
      }))

  // I-POSITION-CLASSES: three anchor class claims stated as one
  // property. A structural refusal at a record-typed position whose fields
  // reject the object is class 13, the anchor class row that
  // I-STRUCTURAL-OTHER also states. A grammar-valid non-canonical member text
  // at the `str`, list, tuple and variant positions draws class 13 at the
  // value path, the row measured at `aded58c` (probe rows
  // `noncanon-member-at-str`, `-list`, `-tuple` and `-variant`). An object
  // with the three shape keys plus another member is a record forwarded to the
  // type check, so its class is the type check's.
  val i_position_classes = and {
    (current.shape == MalformedShape and current.position == PRecordReject)
      implies current.anchorClass == C13,
    Pool.forall(r =>
      implies(
        and { r.shape == MalformedShape, r.position == PRecordReject },
        and {
          r.libForm == LRefusal,
          r.libRefusal == RKStructural,
          r.anchorClass == C13,
        })),
    Pool.forall(r =>
      implies(
        and {
          r.shape == NonCanonicalMember,
          r.position.in(Set(PStr, PListInt, PTupleInt, PVariant)),
        },
        and {
          r.libForm == LRecord,
          r.textPreserved,
          r.anchorClass == C13,
        })),
    Pool.forall(r =>
      implies(
        r.shape == ExtraKeyRecord,
        and {
          r.libForm == LRecord,
          r.textPreserved,
          r.anchorClass == typeCheckClass(r.position),
        })),
  }

  // I-STANDALONE-NONCANONICAL: a standalone non-canonical text is the
  // library's canonicality refusal at the value path; the anchor reports
  // class 12 at an int position and class 13 at every other position
  // (the anchor at the baseline measures class 13 at
  // `states/0/x` for `007` and `-0` at a `str` position, for `007` at a
  // record position, and for both spellings at the list, tuple and variant
  // positions).
  val i_standalone_noncanonical = Pool.forall(r =>
    implies(
      r.shape == StandaloneNonCanonical,
      and {
        r.libRefusal == RKNonCanonical,
        r.libPath == ValuePath,
        r.anchorClass == (if (r.position == PInt) C12 else C13),
      }))

  // I-STATED-POSITIONS: the pool carries exactly the positions each case is
  // stated at. A widened pool restores an unstated class row and a lost row
  // drops a stated one; the set equality fails on either. The two stated sets
  // are named here rather than read from `statedPositions`, so a model that
  // widens the selector cannot satisfy the check by moving its own target.
  val i_stated_positions = and {
    Pool.filter(r => r.shape == UnitObject).map(r => r.position) == StatedUnit,
    Pool.filter(r => r.shape == NullValuePosition).map(r => r.position) == StatedNull,
    current.position.in(statedPositions(current.shape)),
  }

  // I-NULL-VALUE: a bare null at a value position is the library's `null
  // value` refusal at the value path with no class number; the anchor reports
  // class 13 at the `int`, `str` and record positions the contract states.
  val i_null_value = Pool.forall(r =>
    implies(
      r.shape == NullValuePosition,
      and {
        r.libRefusal == RKNullValue,
        r.libPath == ValuePath,
        r.anchorClass == C13,
      }))

  // I-REFUSAL-PAYLOAD: a grammar or canonicality refusal carries the raw value
  // with it: the offending text, and the non-string member
  // value where there is no text to match. An accepted read carries nothing.
  // Both payload kinds have a producing row, so the rule has a witness.
  val i_refusal_payload = and {
    current.libRefusal == RKNone implies current.refusalPayload == NoPayload,
    Pool.forall(r =>
      and {
        implies(
          r.shape.in(Set(NonDecimalMember, StandaloneNonDecimal, StandaloneNonCanonical)),
          r.refusalPayload == TextPayload),
        implies(r.shape == NonStringMemberValue, r.refusalPayload == ValuePayload),
        implies(r.libForm == LRecord, r.refusalPayload == NoPayload),
      }),
    Pool.exists(r => r.refusalPayload == TextPayload),
    Pool.exists(r => r.refusalPayload == ValuePayload),
  }

  // I-VARIANT-NARROW: the exact two-key `tag`/`value` object with a
  // non-string tag stays a record; the anchor reports class 10 at a variant
  // position, class 13 at any other non-record position, and the class 16
  // record collision at a record-typed position.
  val i_variant_narrow = Pool.forall(r =>
    implies(
      r.shape == MalformedVariant,
      and {
        r.libForm == LRecord,
        r.textPreserved,
        r.anchorClass ==
          (if (r.position == PVariant) C10
           else if (r.position.in(Set(PRecordReject, PRecordAccept))) C16
           else C13),
      }))

  // I-HASH-OVERLAP: the value-form rules run before the member-form check, so
  // `s = {"#bigint":"1","x":2}` is the class 9 hash refusal at the member
  // path, not the structural refusal.
  val i_hash_overlap = Pool.forall(r =>
    implies(
      r.shape == HashBesideMember,
      and {
        r.libRefusal == RKHashForm,
        r.libPath == MemberPath,
        r.anchorClass == C9,
      }))

  // I-STANDALONE-NON-DECIMAL: a standalone text outside the grammar is the
  // grammar refusal at the value path, and the anchor's structural pass
  // reports class 10 there (`fixtures/class10-bigint`).
  val i_standalone_non_decimal = Pool.forall(r =>
    implies(
      r.shape == StandaloneNonDecimal,
      and {
        r.libRefusal == RKNonDecimal,
        r.libPath == ValuePath,
        r.anchorClass == C10,
      }))

  // I-VALUE-FORM-INSIDE: a forbidden value form inside s, e or c draws the
  // class 10 value-form refusal at the member path, before the member-form
  // check. `c = [1]` is class 10 at `states/0/x/c/0`.
  val i_value_form_inside = Pool.forall(r =>
    implies(
      r.shape == ValueFormInsideShape,
      and {
        r.libForm == LRefusal,
        r.libRefusal == RKValueForm,
        r.libPath == MemberPath,
        r.anchorClass == C10,
      }))

  // I-UNIT-POSITION: the exact one-key unit object is read as the unit value
  // and written back. The anchor refuses it at class 13 at an `int`, `str` or
  // non-empty tuple position, reports the class 16 record collision at a
  // record-typed position, and accepts it with no class at the unit-type
  // position.
  val i_unit_position = Pool.forall(r =>
    implies(
      r.shape == UnitObject,
      and {
        r.libForm == LUnit,
        r.libRefusal == RKNone,
        r.textPreserved,
        r.anchorClass ==
          (if (r.position.in(Set(PRecordReject, PRecordAccept))) C16
           else if (r.position == PUnitType) NoClass
           else C13),
      }))

  // I-VALID-SHAPE: a structurally valid shape at an int position is read as
  // an integer, and a record-typed position whose fields accept it accepts
  // it. Every other non-record position fails the type-versus-declaration
  // check at class 13.
  val i_valid_shape = Pool.forall(r =>
    implies(
      r.shape == ValidShape,
      r.anchorClass ==
        (if (r.position.in(Set(PInt, PRecordAccept))) NoClass else C13)))

  // I-MISSING-KEY: an object with fewer than the three keys is a record, not
  // a structural input; the library forwards it and the anchor's type check
  // decides the class.
  val i_missing_key = Pool.forall(r =>
    implies(
      r.shape == MissingKeyRecord,
      and {
        r.libForm == LRecord,
        r.textPreserved,
        r.anchorClass == typeCheckClass(r.position),
      }))

  // I-EXTRA-KEY: an object with the three keys plus another member is not the
  // shape; it is a record and is forwarded.
  val i_extra_key = Pool.forall(r =>
    implies(
      r.shape == ExtraKeyRecord,
      r.libForm == LRecord))

  // I-NULL-INSIDE: a null inside s, e or c is refused at the member path, and
  // the anchor classifies class 12 at the object path.
  val i_null_inside = Pool.forall(r =>
    implies(
      r.shape == NullInsideShape,
      and {
        r.libRefusal == RKNullValue,
        r.libPath == MemberPath,
        r.anchorClass == C12,
      }))

  // I-NO-NEW-CLASS: the model's class vocabulary is the anchor's, and every
  // class label in that vocabulary is realised by a shape case. This is a
  // coverage check over the pool, not a membership test on the type.
  val i_no_new_class = and {
    current.anchorClass.in(AnchorClasses),
    Pool.map(r => r.anchorClass) == AnchorClasses,
  }

  run r_valid_record = init.then(all { current' = mk(ValidShape, PStr) }).expect(current.libForm == LRecord)
  run r_valid_preserved = init.then(all { current' = mk(ValidShape, PStr) }).expect(current.textPreserved)
  run r_valid_shape_int = init.then(all { current' = mk(ValidShape, PInt) }).expect(current.anchorClass == NoClass)
  run r_valid_shape_str = init.then(all { current' = mk(ValidShape, PStr) }).expect(current.anchorClass == C13)
  run r_malformed_int = init.then(all { current' = mk(MalformedShape, PInt) }).expect(and { current.libRefusal == RKStructural, current.anchorClass == C12 })
  run r_malformed_path = init.then(all { current' = mk(MalformedShape, PInt) }).expect(current.libPath == ValuePath)
  run r_malformed_str = init.then(all { current' = mk(MalformedShape, PStr) }).expect(current.anchorClass == C13)
  run r_malformed_record_accept = init.then(all { current' = mk(MalformedShape, PRecordAccept) }).expect(current.anchorClass == NoClass)
  run r_non_decimal_member = init.then(all { current' = mk(NonDecimalMember, PInt) }).expect(and { current.libRefusal == RKNonDecimal, current.libPath == MemberPath, current.anchorClass == C10 })
  run r_non_string_member_value = init.then(all { current' = mk(NonStringMemberValue, PInt) }).expect(and { current.libRefusal == RKNonDecimal, current.libPath == MemberPath, current.anchorClass == C10 })
  run r_non_canonical_member_int = init.then(all { current' = mk(NonCanonicalMember, PInt) }).expect(and { current.libForm == LRecord, current.anchorClass == C12 })
  run r_standalone_noncanonical_int = init.then(all { current' = mk(StandaloneNonCanonical, PInt) }).expect(and { current.libRefusal == RKNonCanonical, current.libPath == ValuePath, current.anchorClass == C12 })
  run r_standalone_noncanonical_str = init.then(all { current' = mk(StandaloneNonCanonical, PStr) }).expect(current.anchorClass == C13)
  run r_standalone_noncanonical_record = init.then(all { current' = mk(StandaloneNonCanonical, PRecordReject) }).expect(current.anchorClass == C13)
  run r_null_value_class = init.then(all { current' = mk(NullValuePosition, PInt) }).expect(and { current.libRefusal == RKNullValue, current.libPath == ValuePath, current.anchorClass == C13 })
  run r_null_value_str = init.then(all { current' = mk(NullValuePosition, PStr) }).expect(current.anchorClass == C13)
  run r_variant_class = init.then(all { current' = mk(MalformedVariant, PVariant) }).expect(and { current.libForm == LRecord, current.anchorClass == C10 })
  run r_variant_other_position = init.then(all { current' = mk(MalformedVariant, PStr) }).expect(current.anchorClass == C13)
  run r_variant_record = init.then(all { current' = mk(MalformedVariant, PRecordReject) }).expect(current.anchorClass == C16)
  run r_hash_overlap = init.then(all { current' = mk(HashBesideMember, PInt) }).expect(and { current.libRefusal == RKHashForm, current.libPath == MemberPath, current.anchorClass == C9 })
  run r_value_form_inside_shape = init.then(all { current' = mk(ValueFormInsideShape, PInt) }).expect(and { current.libRefusal == RKValueForm, current.libPath == MemberPath, current.anchorClass == C10 })
  run r_standalone_non_decimal = init.then(all { current' = mk(StandaloneNonDecimal, PStr) }).expect(and { current.libRefusal == RKNonDecimal, current.libPath == ValuePath, current.anchorClass == C10 })
  run r_unit_non_record = init.then(all { current' = mk(UnitObject, PStr) }).expect(and { current.libForm == LUnit, current.anchorClass == C13 })
  run r_unit_record = init.then(all { current' = mk(UnitObject, PRecordReject) }).expect(and { current.libForm == LUnit, current.anchorClass == C16 })
  run r_unit_type_accepted = init.then(all { current' = mk(UnitObject, PUnitType) }).expect(and { current.libForm == LUnit, current.libRefusal == RKNone, current.anchorClass == NoClass })
  run r_payload_text = init.then(all { current' = mk(NonDecimalMember, PInt) }).expect(and { current.libRefusal == RKNonDecimal, current.refusalPayload == TextPayload })
  run r_payload_value = init.then(all { current' = mk(NonStringMemberValue, PInt) }).expect(and { current.libRefusal == RKNonDecimal, current.refusalPayload == ValuePayload })
  run r_missing_key_record = init.then(all { current' = mk(MissingKeyRecord, PInt) }).expect(and { current.libForm == LRecord, current.anchorClass == C13 })
  run r_extra_key_record = init.then(all { current' = mk(ExtraKeyRecord, PStr) }).expect(current.libForm == LRecord)
  run r_null_inside = init.then(all { current' = mk(NullInsideShape, PInt) }).expect(and { current.libPath == MemberPath, current.anchorClass == C12 })
  run r_malformed_record_reject = init.then(all { current' = mk(MalformedShape, PRecordReject) }).expect(and { current.libRefusal == RKStructural, current.anchorClass == C13 })
  run r_non_canonical_member_str = init.then(all { current' = mk(NonCanonicalMember, PStr) }).expect(and { current.libForm == LRecord, current.textPreserved, current.anchorClass == C13 })
  run r_non_canonical_member_list = init.then(all { current' = mk(NonCanonicalMember, PListInt) }).expect(current.anchorClass == C13)
  run r_non_canonical_member_tuple = init.then(all { current' = mk(NonCanonicalMember, PTupleInt) }).expect(current.anchorClass == C13)
  run r_non_canonical_member_variant = init.then(all { current' = mk(NonCanonicalMember, PVariant) }).expect(current.anchorClass == C13)
  run r_extra_key_class = init.then(all { current' = mk(ExtraKeyRecord, PStr) }).expect(and { current.libForm == LRecord, current.anchorClass == C13 })
}
