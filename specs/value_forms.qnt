// Family value forms. The eleven ITF value forms, the four depth-universal
// shape rules and the reader and writer reachability split. Contract:
// the value-form rules, the refusal classes and the no-class allocation.
// AGPL-3.0-or-later.
//
// The model is a finite descriptor of one decoded node. A node carries the
// observable facts the library's value decoder reads: its JSON kind, its
// member count, its hash constructor and the shapes of the values that
// matter. The spec states the accept/refuse decision and the form each
// accepted node carries. Tree depth, byte text and paths are other files.
//
// The record form's value carries its field order in an ordered field list
// (the boundary rules); this module classifies the form and does not model the
// value's members, so the order predicates live in `boundary.qnt` (source
// order) and `writer_determinism.qnt` (insertion order).
module itfValueForms {

  // The eleven ITF value forms as the library reads them. Ten of the
  // eleven map to one constructor each; the uninterpreted-type form is the
  // JSON string, which the library reads as FStr. The eleventh member, FUnit,
  // is the unit accommodation. The value type has no null constructor.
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

  type Refusal =
    | RNone
    | RNullValue
    | RHashUnknown
    | RHashMulti
    | RHashBesideMember
    | RRecordHashField
    | RBareNumber
    | RBadSetShape
    | RBadTupShape
    | RBadMapShape
    | RBigIntNotString
    | RUnserializableShape

  // The class a library refusal reports. The format-level classes follow the
  // family allocation: class 9 for the hash discipline and class 10 for
  // the value-form shapes. The null refusal, the non-decimal text refusal and
  // the `#unserializable` shape refusal are class-free: the allocation assigns
  // the `#unserializable` shape no class. The consumer's declared type decides
  // the rest.
  type ClassNo = C9 | C10 | NoClass

  type NodeKind = NBool | NString | NNumber | NNull | NList | NObject

  type HashKey =
    | HNone
    | HBigint
    | HSet
    | HTup
    | HMap
    | HUnserializable
    | HUnknown

  // One decoded node. Only the flags relevant to the hash forms are read.
  type Node = {
    kind: NodeKind,
    members: int,
    hashKeys: int,
    hashKey: HashKey,
    hashValueIsArray: bool,
    hashValueIsString: bool,
    mapEntriesArePairs: bool,
    tagIsString: bool,
    exactTagValue: bool,
    exactUnitTag: bool,
    recordHashField: bool,
  }

  pure def plain(k: NodeKind): Node = {
    kind: k,
    members: 0,
    hashKeys: 0,
    hashKey: HNone,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: false,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  pure def hashNode(
    k: HashKey,
    members: int,
    valueIsArray: bool,
    valueIsString: bool
  ): Node = {
    kind: NObject,
    members: members,
    hashKeys: 1,
    hashKey: k,
    hashValueIsArray: valueIsArray,
    hashValueIsString: valueIsString,
    mapEntriesArePairs: false,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  pure def mapNonArrayNode: Node = {
    kind: NObject,
    members: 1,
    hashKeys: 1,
    hashKey: HMap,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: true,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  pure def mapNode(pairs: bool): Node = {
    kind: NObject,
    members: 1,
    hashKeys: 1,
    hashKey: HMap,
    hashValueIsArray: true,
    hashValueIsString: false,
    mapEntriesArePairs: pairs,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  pure def variantNode(tagIsStr: bool): Node = {
    kind: NObject,
    members: 2,
    hashKeys: 0,
    hashKey: HNone,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: false,
    tagIsString: tagIsStr,
    exactTagValue: true,
    exactUnitTag: false,
    recordHashField: false,
  }

  // A third member makes the object a record even when its tag is a string,
  // so the exactness half of the variant rule and the tag-type half are
  // separate cells.
  pure def variantExtraNode: Node = {
    kind: NObject,
    members: 3,
    hashKeys: 0,
    hashKey: HNone,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: false,
    tagIsString: true,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  pure def unitNode(members: int): Node = {
    kind: NObject,
    members: members,
    hashKeys: 0,
    hashKey: HNone,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: false,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: true,
    recordHashField: false,
  }

  pure def multiHashNode: Node = {
    kind: NObject,
    members: 2,
    hashKeys: 2,
    hashKey: HBigint,
    hashValueIsArray: false,
    hashValueIsString: true,
    mapEntriesArePairs: false,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  pure def recordNode(hashField: bool): Node = {
    kind: NObject,
    members: 1,
    hashKeys: 0,
    hashKey: HNone,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: false,
    tagIsString: false,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: hashField,
  }

  // A one-member object whose tag is a string but not UNIT: a record by
  // the boundary clause ("A one-member object whose `tag` is not `UNIT` stays a
  // record"), and the shape the unit claim's boundary needs in the pool.
  pure def tagOnlyNode: Node = {
    kind: NObject,
    members: 1,
    hashKeys: 0,
    hashKey: HNone,
    hashValueIsArray: false,
    hashValueIsString: false,
    mapEntriesArePairs: false,
    tagIsString: true,
    exactTagValue: false,
    exactUnitTag: false,
    recordHashField: false,
  }

  // The class a library refusal reports. The `#unserializable` shape carries
  // no class: the family allocation has no row for it.
  pure def classOf(r: Refusal): ClassNo =
    if (r == RHashUnknown) C9
    else if (r == RHashMulti) C9
    else if (r == RHashBesideMember) C9
    else if (r == RRecordHashField) C9
    else if (r == RBareNumber) C10
    else if (r == RBadSetShape) C10
    else if (r == RBadTupShape) C10
    else if (r == RBadMapShape) C10
    else NoClass

  // The single value-decode refusal for a node, or RNone when the node is
  // accepted. The shape-selection procedure is the shipped contract's ordered set of
  // syntactic attempts (the value-form clause): null, bare number, the hash shape,
  // then the constructor dispatch, then the shape and record readings. The
  // order settles the overlap cases, so a `#bigint` object with a second
  // member is the hash-shape refusal before any member-form check applies.
  pure def refusalOf(n: Node): Refusal =
    if (n.kind == NNull) RNullValue
    else if (n.kind == NNumber) RBareNumber
    else if (n.kind != NObject) RNone
    else if (n.hashKeys > 1) RHashMulti
    else if (n.hashKeys == 1 and n.members > 1) RHashBesideMember
    else if (n.hashKey == HUnknown) RHashUnknown
    else if (n.hashKey == HNone and n.recordHashField) RRecordHashField
    else if (n.hashKey == HBigint and not(n.hashValueIsString)) RBigIntNotString
    else if (n.hashKey == HUnserializable and not(n.hashValueIsString)) RUnserializableShape
    else if (n.hashKey == HSet and not(n.hashValueIsArray)) RBadSetShape
    else if (n.hashKey == HTup and not(n.hashValueIsArray)) RBadTupShape
    else if (n.hashKey == HMap and not(n.hashValueIsArray and n.mapEntriesArePairs))
      RBadMapShape
    else RNone

  pure def accepted(n: Node): bool = refusalOf(n) == RNone

  // The region a value sits in on the read path. ValuePosition is an
  // expression position, the value of a `vars` name at every depth
  // (the value-form clause). The three carried regions are the trace `#meta`
  // content, an extra top-level member's value and a non-vars state member;
  // the reader decodes those regions and the value-form rules do not apply
  // there. The names agree with the writer module's region dimension.
  type Region = ValuePosition | TraceMeta | TopExtra | StateExtra

  pure def CarriedRegions: Set[Region] = Set(TraceMeta, TopExtra, StateExtra)

  // The reader half of the value-form domain rule (the value-form clause): the
  // value-form refusal applies at an expression position and nowhere else.
  // In the three carried regions the reader reads decoded JSON, so the same
  // node draws no value-form refusal there. A consumer
  // that applied `refusalOf` to a `#meta` node would refuse a bare number
  // or a null in a carried region; this function is the region-relative
  // law, the reader-side sibling of the writer's `writableValue`.
  pure def readerRefusalOf(n: Node, r: Region): Refusal =
    if (r.in(CarriedRegions)) RNone
    else refusalOf(n)

  // The form an accepted node carries. A variant needs exactly the two keys
  // tag/value with a string tag; a two-key object with a non-string tag
  // stays a record. A unit needs exactly the one tag member read as UNIT.
  pure def formOf(n: Node): Form =
    if (n.kind == NBool) FBool
    else if (n.kind == NString) FStr
    else if (n.kind == NList) FList
    else if (n.hashKey == HBigint) FBigInt
    else if (n.hashKey == HSet) FSet
    else if (n.hashKey == HTup) FTup
    else if (n.hashKey == HMap) FMap
    else if (n.hashKey == HUnserializable) FUnserializable
    else if (n.exactTagValue and n.tagIsString) FVariant
    else if (n.exactUnitTag and n.members == 1) FUnit
    else FRecord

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

  // The bounded pool: one representative per contract shape.
  pure def Pool: Set[Node] = Set(
    plain(NBool),
    plain(NString),
    plain(NList),
    plain(NNumber),
    plain(NNull),
    hashNode(HBigint, 1, false, true),
    hashNode(HBigint, 1, false, false),
    multiHashNode,
    hashNode(HBigint, 2, false, true),
    hashNode(HSet, 1, true, false),
    hashNode(HSet, 1, false, false),
    hashNode(HTup, 1, true, false),
    hashNode(HTup, 1, false, false),
    mapNode(true),
    mapNode(false),
    mapNonArrayNode,
    hashNode(HUnserializable, 1, false, true),
    hashNode(HUnserializable, 1, false, false),
    hashNode(HUnknown, 1, false, true),
    variantNode(true),
    variantNode(false),
    variantExtraNode,
    tagOnlyNode,
    unitNode(1),
    unitNode(2),
    recordNode(false),
    recordNode(true)
  )

  var node: Node

  action init = all {
    nondet n = Pool.oneOf()
    node' = n
  }

  action visit = all {
    nondet n = Pool.oneOf()
    node' = n
  }

  action step = any { visit }

  // I-NO-NULL: a bare null is never an accepted value, and the refusal is
  // class-free (the no-class rule).
  val i_no_null = Pool.forall(n =>
    implies(n.kind == NNull, refusalOf(n) == RNullValue))

  // I-NO-BARE-NUMBER: a bare JSON number is never an accepted value.
  val i_no_bare_number = Pool.forall(n =>
    implies(n.kind == NNumber, refusalOf(n) == RBareNumber))

  // I-FORMS-CLOSED: the pool's accepted nodes realise the whole form
  // vocabulary, so every form the contract admits has a modelled
  // representative. A membership test on the type cannot fail; this coverage
  // check can.
  val i_forms_closed = and {
    Pool.filter(n => accepted(n)).map(n => formOf(n)) == AllForms,
    Pool.forall(n => implies(accepted(n), formOf(n).in(AllForms))),
    accepted(node) implies formOf(node).in(AllForms),
  }

  // I-HASH-SINGLE: an accepted hash form has exactly one member.
  val i_hash_single = Pool.forall(n =>
    implies(
      and { accepted(n), n.hashKeys == 1 },
      n.members == 1))

  // I-HASH-CLASS: every hash-discipline refusal reports class 9.
  val i_hash_class = Pool.forall(n =>
    implies(
      refusalOf(n).in(Set(RHashUnknown, RHashMulti, RHashBesideMember, RRecordHashField)),
      classOf(refusalOf(n)) == C9))

  // I-SHAPE-CLASS: the bare-number and container-shape refusals report
  // class 10. The `#unserializable` shape sits outside the set: the adopted
  // the family allocation assigns it no class.
  val i_shape_class = Pool.forall(n =>
    implies(
      refusalOf(n).in(Set(RBareNumber, RBadSetShape, RBadTupShape, RBadMapShape)),
      classOf(refusalOf(n)) == C10))

  // I-CLASS-FREE: the null refusal, the non-decimal text refusal and the
  // `#unserializable` shape refusal carry no class number, and all three are
  // produced by the pool. The first clause is the state-anchored restatement,
  // the pool clauses are the coverage half.
  val i_class_free = and {
    implies(
      refusalOf(node).in(Set(RNullValue, RBigIntNotString, RUnserializableShape)),
      classOf(refusalOf(node)) == NoClass),
    Pool.forall(n =>
      implies(
        refusalOf(n).in(Set(RNullValue, RBigIntNotString, RUnserializableShape)),
        classOf(refusalOf(n)) == NoClass)),
    Pool.exists(n => refusalOf(n) == RNullValue),
    Pool.exists(n => refusalOf(n) == RBigIntNotString),
    Pool.exists(n => refusalOf(n) == RUnserializableShape),
  }

  // I-BIGINT-TEXT: a `#bigint` member whose value is not a JSON string is the
  // non-decimal integer text refusal, not a value-form refusal.
  val i_bigint_text = Pool.forall(n =>
    implies(refusalOf(n) == RBigIntNotString, and {
      n.hashKey == HBigint,
      not(n.hashValueIsString),
    }))

  // I-UNSERIALIZABLE-SHAPE: a `#unserializable` member whose value is not a
  // JSON string matches no accepted form and is the `#unserializable` shape
  // refusal. The string-valued member is accepted.
  val i_unserializable_shape = and {
    implies(
      and { node.hashKey == HUnserializable, not(node.hashValueIsString) },
      refusalOf(node) == RUnserializableShape),
    Pool.forall(n =>
      implies(
        and { n.hashKey == HUnserializable, not(n.hashValueIsString) },
        refusalOf(n) == RUnserializableShape)),
    Pool.forall(n =>
      implies(
        and { n.hashKey == HUnserializable, n.hashValueIsString },
        and { accepted(n), formOf(n) == FUnserializable })),
    Pool.exists(n => refusalOf(n) == RUnserializableShape),
  }

  // I-VARIANT-TAG: a two-key tag/value object is a variant only when its
  // tag is a JSON string; otherwise it stays a record.
  val i_variant_tag = Pool.forall(n =>
    implies(
      and { n.exactTagValue, not(n.tagIsString) },
      formOf(n) == FRecord))

  // I-VARIANT-EXACT: a variant needs exactly the two tag/value keys. An
  // object with a string tag and a third member stays a record, so the
  // exactness half of the rule is observed independently of the tag type.
  val i_variant_exact = Pool.forall(n =>
    implies(
      and { n.tagIsString, not(n.exactTagValue) },
      formOf(n) == FRecord))

  // I-UNIT-EXACT: the unit reading needs exactly the one tag member.
  val i_unit_exact = Pool.forall(n =>
    implies(formOf(n) == FUnit, and { n.exactUnitTag, n.members == 1 }))

  // I-UNSERIALIZABLE-FORM: the form has its own constructor, never a record.
  val i_unserializable_form = Pool.forall(n =>
    implies(n.hashKey == HUnserializable, formOf(n) == FUnserializable))

  // I-READABLE-VALUE-REGION: the reader half of the value-form domain rule,
  // one clause per direction (the value-form clause): the same bare number and the
  // same null draw their refusals at an expression position and draw none
  // in the three carried regions. The state clauses read the walked node;
  // the pool clauses carry the coverage half; the concrete clauses pin the
  // two named nodes in all four regions.
  val i_readable_value_region = and {
    readerRefusalOf(node, ValuePosition) == refusalOf(node),
    CarriedRegions.forall(r => readerRefusalOf(node, r) == RNone),
    Pool.forall(n => readerRefusalOf(n, ValuePosition) == refusalOf(n)),
    Pool.forall(n => CarriedRegions.forall(r => readerRefusalOf(n, r) == RNone)),
    readerRefusalOf(plain(NNumber), ValuePosition) == RBareNumber,
    readerRefusalOf(plain(NNull), ValuePosition) == RNullValue,
    readerRefusalOf(plain(NNumber), TraceMeta) == RNone,
    readerRefusalOf(plain(NNumber), TopExtra) == RNone,
    readerRefusalOf(plain(NNumber), StateExtra) == RNone,
    readerRefusalOf(plain(NNull), TraceMeta) == RNone,
    readerRefusalOf(plain(NNull), TopExtra) == RNone,
    readerRefusalOf(plain(NNull), StateExtra) == RNone,
  }

  // Contract runs: each pins one documented cell.
  run r_bool = init.then(all { node' = plain(NBool) }).expect(formOf(node) == FBool)
  run r_string = init.then(all { node' = plain(NString) }).expect(formOf(node) == FStr)
  run r_null_refused = init.then(all { node' = plain(NNull) }).expect(refusalOf(node) == RNullValue)
  run r_bare_number_refused = init.then(all { node' = plain(NNumber) }).expect(refusalOf(node) == RBareNumber)
  run r_bigint_ok = init.then(all { node' = hashNode(HBigint, 1, false, true) }).expect(formOf(node) == FBigInt)
  run r_bigint_non_string = init.then(all { node' = hashNode(HBigint, 1, false, false) }).expect(refusalOf(node) == RBigIntNotString)
  run r_set_ok = init.then(all { node' = hashNode(HSet, 1, true, false) }).expect(formOf(node) == FSet)
  run r_set_not_array = init.then(all { node' = hashNode(HSet, 1, false, false) }).expect(refusalOf(node) == RBadSetShape)
  run r_tup_not_array = init.then(all { node' = hashNode(HTup, 1, false, false) }).expect(refusalOf(node) == RBadTupShape)
  run r_map_not_pairs = init.then(all { node' = mapNode(false) }).expect(refusalOf(node) == RBadMapShape)
  run r_map_not_array = init.then(all { node' = mapNonArrayNode }).expect(refusalOf(node) == RBadMapShape)
  run r_unserializable_ok = init.then(all { node' = hashNode(HUnserializable, 1, false, true) }).expect(formOf(node) == FUnserializable)
  run r_unserializable_non_string = init.then(all { node' = hashNode(HUnserializable, 1, false, false) }).expect(refusalOf(node) == RUnserializableShape)
  run r_variant_ok = init.then(all { node' = variantNode(true) }).expect(formOf(node) == FVariant)
  run r_variant_bad_tag_is_record = init.then(all { node' = variantNode(false) }).expect(formOf(node) == FRecord)
  run r_variant_extra_member_is_record = init.then(all { node' = variantExtraNode }).expect(formOf(node) == FRecord)
  run r_unit_ok = init.then(all { node' = unitNode(1) }).expect(formOf(node) == FUnit)
  run r_unit_extra_member_is_record = init.then(all { node' = unitNode(2) }).expect(formOf(node) == FRecord)
  run r_unknown_hash = init.then(all { node' = hashNode(HUnknown, 1, false, true) }).expect(refusalOf(node) == RHashUnknown)
  run r_two_hash_keys = init.then(all { node' = multiHashNode }).expect(refusalOf(node) == RHashMulti)
  run r_hash_beside_member = init.then(all { node' = hashNode(HBigint, 2, false, true) }).expect(refusalOf(node) == RHashBesideMember)
  run r_record_hash_field = init.then(all { node' = recordNode(true) }).expect(refusalOf(node) == RRecordHashField)
  run r_tag_only_record = init.then(all { node' = tagOnlyNode }).expect(formOf(node) == FRecord)
  // The reader region rule's two directions: the same bare number and a
  // null sit in the three carried regions with no refusal, and the same
  // nodes draw their refusals at an expression position.
  run r_reader_carried_none = init.then(all { node' = plain(NNumber) }).expect(and {
    CarriedRegions.forall(r => readerRefusalOf(node, r) == RNone),
    readerRefusalOf(plain(NNull), TraceMeta) == RNone,
    readerRefusalOf(plain(NNull), TopExtra) == RNone,
    readerRefusalOf(plain(NNull), StateExtra) == RNone,
  })
  run r_reader_expression_refused = init.then(all { node' = plain(NNumber) }).expect(and {
    readerRefusalOf(node, ValuePosition) == RBareNumber,
    readerRefusalOf(plain(NNull), ValuePosition) == RNullValue,
  })
}
