// Family trace structure. The top-level object, vars, states, #meta, the
// state-index wire form, loop, params and members beyond the five, plus the
// `:meta` value-carrying fact: the trace value's `:meta` key holds the
// member's decoded value.
// Contract: the trace-structure rules and the tagged-outcome surface.
// AGPL-3.0-or-later.
//
// The model is one descriptor per trace. Shape clauses that a declaration
// cannot change belong to the library; the consumer owns the declared type
// and the integer reading. Two format rules shape this file beyond the
// type-blind core: a state that omits a `vars` name is a
// trace-shape refusal, and the `loop` member and a state `#meta.index` are
// bare JSON integers whose lexemes are decimal text under the integer-text rule - a non-integer
// member and a non-decimal or non-canonical lexeme are separate refusals.
// The pool-completeness guard `i_pool_shapes` gives every contract shape in
// the vocabulary a pool row, so a refusal arm without a witness is a failing
// invariant and not a silently unexercised arm (the sibling modules carry
// the same guard class).
module itfTraceStructure {

  type VarsShape =
    | VMissing
    | VNotArray
    | VEmpty
    | VNonStringElement
    | VEmptyElement
    | VOk

  type StatesShape =
    | SMissing
    | SNotArray
    | SEmpty
    | SStateNotObject
    | SOk

  // A state defines a value for every name in `vars` (the trace-structure clause). A state
  // that omits one is a trace-shape refusal; a state that covers them all is
  // accepted. The model states the fact per trace, so one flag carries it:
  // the flag reads as the exists form, some state omits a `vars` name, which
  // is the form the refusal rule needs. The count and the identity of the
  // omitting states are facts no shipped contract sentence distinguishes, so the flag
  // hides nothing the contract states.
  type StateCoversVars = SCoversAll | SOmitsVar

  type MetaShape = MAbsent | MNotObject | MOk

  // The state-index wire form. A `#meta.index` that is not an integer at all
  // is the class 6 shape clause. An integer lexeme that leaves the
  // `[-][0-9]+` grammar is the non-decimal text refusal, and a grammar-valid
  // non-canonical lexeme is the non-canonical text refusal; both are
  // class-free because the consumer assigns their class (the trace-structure clause).
  type StateMetaShape =
    | SMAbsent
    | SMNotObject
    | SMIndexNotInt
    | SMIndexNonDecimal
    | SMIndexNonCanonical
    | SMOk

  type LoopShape = LAbsent | LNotInt | LNonDecimal | LNonCanonical | LOk

  type ParamsShape =
    | PAbsent
    | PNotArray
    | PEmpty
    | PEmptyStringElement
    | PNonStringElement
    | PNonEmptyStrings

  // The trace value's `:params` report (the trace-structure clause and the API-surface clause, the tagged-outcome surface). An
  // absent member reports nil; a carried array reports an array, empty or
  // not. The reported value is an observable separate from the accepted
  // shape, so the contract can compare the two rather than restate one.
  type ReportedParams = RPNil | RPArray

  // The decoded value of one carried extra member. The report's value for a
  // name is the member's decoded JSON (the trace-structure clause, the tagged-outcome surface); the model carries an
  // opaque token per name, so the two sides compare by identity without
  // modelling JSON.
  type JsonValue = JVOne | JVTwo | JVThree | JVFour

  // One extra top-level member: its name and the value it carries. Each key
  // of `:extras` holds the member's value, and the value is the format's
  // decoded JSON, carried without interpretation (the trace-structure clause, the tagged-outcome surface).
  type ExtraMember = { name: str, value: JsonValue }

  type Refusal =
    | RNone
    | RTraceShape
    | RStateShape
    | RVarsName
    | RStateMeta
    | RLoopShape
    | RParamsShape
    | RParamElement
    | RNonDecimalText
    | RNonCanonicalText

  type ClassNo = C2 | C4 | C6 | C7 | C8 | C15 | NoClass

  // The trace descriptor. `extras` is the set of members the decode carries
  // unread, one entry per member with the member's decoded value; `reported`
  // is the same set as the decode puts it on the trace value's `:extras` key
  // (the API-surface clause). Section the trace-structure clause states both observables, so they are separate
  // fields and the contract compares them instead of restating one from the
  // other: the value-carrying half of the rule is the comparison of the two
  // pairs, which a name-set-only model cannot state.
  type Trace = {
    isObject: bool,
    vars: VarsShape,
    states: StatesShape,
    stateCoversVars: StateCoversVars,
    traceMeta: MetaShape,
    stateMeta: StateMetaShape,
    loop: LoopShape,
    params: ParamsShape,
    reportedParams: ReportedParams,
    extras: Set[ExtraMember],
    reported: Set[ExtraMember],
    traceMetaValue: JsonValue,
    reportedMetaValue: JsonValue,
  }

  pure def trace(
    isObj: bool,
    v: VarsShape,
    st: StatesShape,
    cv: StateCoversVars,
    tm: MetaShape,
    sm: StateMetaShape,
    lp: LoopShape,
    pr: ParamsShape,
    rp: ReportedParams,
    ex: Set[ExtraMember],
    rep: Set[ExtraMember],
    tmv: JsonValue,
    rmv: JsonValue
  ): Trace = {
    isObject: isObj,
    vars: v,
    states: st,
    stateCoversVars: cv,
    traceMeta: tm,
    stateMeta: sm,
    loop: lp,
    params: pr,
    reportedParams: rp,
    extras: ex,
    reported: rep,
    traceMetaValue: tmv,
    reportedMetaValue: rmv,
  }

  pure def classOf(r: Refusal): ClassNo =
    if (r == RTraceShape) C2
    else if (r == RStateShape) C4
    else if (r == RVarsName) C15
    else if (r == RStateMeta) C6
    else if (r == RLoopShape) C7
    else if (r == RParamsShape) C8
    else if (r == RParamElement) C8
    else NoClass

  // The single trace-structure refusal, or RNone. The order follows the
  // decoder's descent: the container, then vars, states, the two #meta
  // shapes, loop and params. The lexeme refusals of the wire-form integers
  // sit with their member shapes: the shape check (integer or not) precedes
  // the text checks, and a non-decimal lexeme precedes a non-canonical one.
  pure def refusalOf(t: Trace): Refusal =
    if (not(t.isObject)) RTraceShape
    else if (t.vars == VMissing or t.vars == VNotArray or t.vars == VNonStringElement)
      RTraceShape
    else if (t.vars == VEmpty or t.vars == VEmptyElement) RVarsName
    else if (t.states == SMissing or t.states == SNotArray) RTraceShape
    else if (t.states == SStateNotObject) RStateShape
    else if (t.states == SOk and t.stateCoversVars == SOmitsVar) RTraceShape
    else if (t.traceMeta == MNotObject) RTraceShape
    else if (t.stateMeta == SMNotObject or t.stateMeta == SMIndexNotInt) RStateMeta
    else if (t.stateMeta == SMIndexNonDecimal) RNonDecimalText
    else if (t.stateMeta == SMIndexNonCanonical) RNonCanonicalText
    else if (t.loop == LNotInt) RLoopShape
    else if (t.loop == LNonDecimal) RNonDecimalText
    else if (t.loop == LNonCanonical) RNonCanonicalText
    else if (t.params == PNotArray) RParamsShape
    else if (t.params == PNonStringElement) RParamElement
    else RNone

  pure def accepted(t: Trace): bool = refusalOf(t) == RNone

  // The reported extra top-level member names: every member beyond the five
  // is carried unread and its names are reported as the keys of `:extras`
  // (the API-surface clause, the trace-structure clause). The report is read
  // from its own field, which the decode populates, so a comparison against
  // the carried set is a check of two observables and not a restatement of
  // one.
  pure def reportedExtras(t: Trace): Set[str] = t.reported.map(m => m.name)

  // The carried extra member names, read from the carried set.
  pure def carriedExtras(t: Trace): Set[str] = t.extras.map(m => m.name)

  // The value-carrying half of the extras rule: the report's pairs equal the
  // carried pairs, so the report is total over the carried names and each
  // reported name holds that member's decoded value (the trace-structure clause, the tagged-outcome surface).
  pure def extrasValuesAgree(t: Trace): bool = t.reported == t.extras

  pure def canonicalExtras: Set[ExtraMember] = Set(
    { name: "alpha", value: JVOne },
    { name: "beta", value: JVTwo },
    { name: "gamma", value: JVThree },
  )

  // The trace value carries params as data: an empty array is empty data, an
  // array whose elements are strings (the empty string included) is carried
  // unchanged. The empty-string rule applies to `params` elements; the
  // non-empty rule belongs to `vars` names alone (the trace-structure clause).
  pure def paramsCarried(t: Trace): bool =
    t.params.in(Set(PEmpty, PEmptyStringElement, PNonEmptyStrings))

  // The member name the unbounded member-set rule adds. It is not one of the
  // sampled names, so the rule reaches past the run set.
  pure def freshMember: str = "delta"

  // One more top-level member name on a trace, for the unbounded rule: the
  // decode carries the member unread and records its name on the report.
  pure def withExtra(t: Trace, name: str): Trace =
    t.with("extras", t.extras.union(Set({ name: name, value: JVFour })))
      .with("reported", t.reported.union(Set({ name: name, value: JVFour })))

  pure def okTrace: Trace = trace(true, VOk, SOk, SCoversAll, MOk, SMOk, LOk, PEmpty, RPArray, Set(), Set(), JVOne, JVOne)

  pure def noMetaTrace: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def emptyParams: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PEmpty, RPArray, Set(), Set(), JVOne, JVOne)

  pure def nonEmptyParams: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PNonEmptyStrings, RPArray, Set(), Set(), JVOne, JVOne)

  pure def paramsNumber: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PNotArray, RPNil, Set(), Set(), JVOne, JVOne)

  pure def paramsBadElement: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PNonStringElement, RPNil, Set(), Set(), JVOne, JVOne)

  pure def paramsEmptyElement: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PEmptyStringElement, RPArray, Set(), Set(), JVOne, JVOne)

  pure def varsEmpty: Trace = trace(true, VEmpty, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def varsBadElement: Trace = trace(true, VNonStringElement, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def varsEmptyName: Trace = trace(true, VEmptyElement, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def statesEmpty: Trace = trace(true, VOk, SEmpty, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def stateNotObject: Trace = trace(true, VOk, SStateNotObject, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def stateOmitsVar: Trace = trace(true, VOk, SOk, SOmitsVar, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def metaNotObject: Trace = trace(true, VOk, SOk, SCoversAll, MNotObject, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def stateMetaNotObject: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMNotObject, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def stateMetaIndexNotInt: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMIndexNotInt, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def stateMetaIndexNonDecimal: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMIndexNonDecimal, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def stateMetaIndexNonCanonical: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMIndexNonCanonical, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def loopNotInt: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LNotInt, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def loopNonDecimal: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LNonDecimal, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def loopNonCanonical: Trace = trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LNonCanonical, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def topNotObject: Trace = trace(false, VMissing, SMissing, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  // A well-formed object whose `vars` member is absent. the ITF format requires
  // `vars`, so the absence is not ADR-legal and the accept-iff reading of
  // the trace-structure clause refuses it as a trace-shape refusal. The pool states the
  // object form separately from the not-an-object form above.
  pure def varsMissingObject: Trace = trace(true, VMissing, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  // A well-formed object whose `states` member is absent: the same rule.
  pure def statesMissingObject: Trace = trace(true, VOk, SMissing, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  // A well-formed object whose `vars` member is not an array, and one whose
  // `states` member is not an array. The corpus carries the two fixtures and
  // the reference refuses them at class 2; the pool rows are the arms'
  // witnesses, so the arms are not dead (the pool-completeness guard).
  pure def varsNotArray: Trace = trace(true, VNotArray, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def statesNotArray: Trace = trace(true, VOk, SNotArray, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent, RPNil, Set(), Set(), JVOne, JVOne)

  pure def extraMembers: Trace =
    trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent,
      RPNil, canonicalExtras, canonicalExtras, JVOne, JVOne)

  // The report that names every carried member but carries a different value
  // for one of them: the row the value-carrying rule exists for (the trace-structure clause,
  // the tagged-outcome surface). The names agree and the values do not.
  pure def mismatchedExtraValue: Trace =
    trace(true, VOk, SOk, SCoversAll, MAbsent, SMAbsent, LAbsent, PAbsent,
      RPNil,
      canonicalExtras,
      canonicalExtras.exclude(Set({ name: "alpha", value: JVOne }))
        .union(Set({ name: "alpha", value: JVFour })), JVOne, JVOne)

  // A trace whose `#meta` member is present and an object: the carried value
  // and the report agree (the trace-structure clause, the tagged-outcome surface). Its mismatch twin below is the
  // falsifying row of the value-carrying rule.
  pure def metaValueOk: Trace =
    trace(true, VOk, SOk, SCoversAll, MOk, SMOk, LOk, PEmpty, RPArray, Set(), Set(), JVOne, JVOne)

  // The report whose `:meta` value differs from the carried value: the row
  // the value-carrying rule exists for (the trace-structure clause, the tagged-outcome surface). The shape is
  // accepted; the value report is what fails the agreement.
  pure def metaValueMismatch: Trace =
    trace(true, VOk, SOk, SCoversAll, MOk, SMOk, LOk, PEmpty, RPArray, Set(), Set(), JVOne, JVTwo)

  pure def Pool: Set[Trace] = Set(
    okTrace,
    noMetaTrace,
    emptyParams,
    nonEmptyParams,
    paramsNumber,
    paramsBadElement,
    paramsEmptyElement,
    varsEmpty,
    varsBadElement,
    varsEmptyName,
    statesEmpty,
    stateNotObject,
    stateOmitsVar,
    metaNotObject,
    stateMetaNotObject,
    stateMetaIndexNotInt,
    stateMetaIndexNonDecimal,
    stateMetaIndexNonCanonical,
    loopNotInt,
    loopNonDecimal,
    loopNonCanonical,
    topNotObject,
    varsMissingObject,
    statesMissingObject,
    varsNotArray,
    statesNotArray,
    extraMembers,
    mismatchedExtraValue,
    metaValueOk,
    metaValueMismatch
  )

  var traceState: Trace

  action init = all {
    nondet t = Pool.oneOf()
    traceState' = t
  }

  action visit = all {
    nondet t = Pool.oneOf()
    traceState' = t
  }

  action step = any { visit }

  // I-TRACE-OBJECT: a top level that is not an object is class 2.
  val i_trace_object = Pool.forall(t =>
    implies(not(t.isObject), classOf(refusalOf(t)) == C2))

  // I-VARS-NAME: an empty vars array or an empty name is class 15
  //.
  val i_vars_name = Pool.forall(t =>
    implies(
      t.vars.in(Set(VEmpty, VEmptyElement)),
      classOf(refusalOf(t)) == C15))

  // I-VARS-ELEMENT: a non-string vars element is class 2.
  val i_vars_element = Pool.forall(t =>
    implies(t.vars == VNonStringElement, classOf(refusalOf(t)) == C2))

  // I-STATE-OBJECT: a state that is not an object is class 4.
  val i_state_object = Pool.forall(t =>
    implies(t.states == SStateNotObject, classOf(refusalOf(t)) == C4))

  // I-STATE-COVERS-VARS: a state that omits a `vars` name is a trace-shape
  // refusal (the trace-structure clause), and a state that covers them all is accepted.
  val i_state_covers_vars = and {
    implies(traceState.stateCoversVars == SOmitsVar, refusalOf(traceState) == RTraceShape),
    Pool.forall(t =>
      implies(t.stateCoversVars == SOmitsVar, refusalOf(t) == RTraceShape)),
    Pool.exists(t => and { t.stateCoversVars == SOmitsVar, refusalOf(t) == RTraceShape }),
  }

  // I-EMPTY-STATES: an empty states array is accepted by the library. An
  // empty array of objects is still an array of objects, and the deviation
  // ledger names the empty `vars` refusal, not the states one.
  val i_empty_states = Pool.forall(t =>
    implies(t.states == SEmpty, refusalOf(t) == RNone))

  // I-TRACE-META: the trace #meta is optional; a present non-object member
  // is class 2. Absence and a wrong shape are distinct (the trace-structure clause).
  val i_trace_meta = Pool.forall(t =>
    and {
      implies(
        and { t.traceMeta == MAbsent, t.isObject, t.vars == VOk, t.states == SOk, t.stateCoversVars == SCoversAll },
        refusalOf(t) != RTraceShape),
      implies(t.traceMeta == MNotObject, classOf(refusalOf(t)) == C2),
    })

  // I-STATE-META: a state #meta that is not an object, and an index that is
  // not an integer, are the class 6 shape clause.
  val i_state_meta = Pool.forall(t =>
    implies(
      t.stateMeta.in(Set(SMNotObject, SMIndexNotInt)),
      classOf(refusalOf(t)) == C6))

  // I-WIRE-FORM-LEXEMES: the loop member and a state #meta.index are bare
  // JSON integers, so the integer-text rules apply to their lexemes (the integer-text rule,
  // the trace-structure clause). A non-decimal lexeme is the non-decimal text refusal and a
  // non-canonical lexeme is the non-canonical text refusal; both are
  // class-free, and both are produced by the pool.
  val i_wire_form_lexemes = and {
    implies(
      refusalOf(traceState).in(Set(RNonDecimalText, RNonCanonicalText)),
      classOf(refusalOf(traceState)) == NoClass),
    Pool.forall(t =>
      implies(t.loop == LNonDecimal, refusalOf(t) == RNonDecimalText)),
    Pool.forall(t =>
      implies(t.loop == LNonCanonical, refusalOf(t) == RNonCanonicalText)),
    Pool.forall(t =>
      implies(t.stateMeta == SMIndexNonDecimal, refusalOf(t) == RNonDecimalText)),
    Pool.forall(t =>
      implies(t.stateMeta == SMIndexNonCanonical, refusalOf(t) == RNonCanonicalText)),
    Pool.forall(t =>
      implies(
        refusalOf(t).in(Set(RNonDecimalText, RNonCanonicalText)),
        classOf(refusalOf(t)) == NoClass)),
    Pool.exists(t => refusalOf(t) == RNonDecimalText),
    Pool.exists(t => refusalOf(t) == RNonCanonicalText),
  }

  // I-LOOP: a loop that is present and not an integer is the class 7 shape
  // clause. Absence is admitted (the trace-structure clause).
  val i_loop = Pool.forall(t =>
    implies(t.loop == LNotInt, classOf(refusalOf(t)) == C7))

  // I-PARAMS-DATA: an empty and a non-empty params array are both accepted
  // and carried as data, the empty string included as a valid element
  // (the trace-structure clause).
  val i_params_data = Pool.forall(t =>
    implies(paramsCarried(t), and { refusalOf(t) == RNone, accepted(t) }))

  // I-PARAMS-REPORTED: the reader exposes an absent `params` member as nil
  // and an empty `params` array as an empty JSON array, and the two differ
  // (the trace-structure clause and the API-surface clause, the tagged-outcome surface). The empty array is carried data and stays
  // carried; the absent member is not reported as an array. The accepted
  // shape and the reported value are separate observables, so a decode that
  // drops the empty array to nil, or reports the absent member as an array,
  // fails this law.
  val i_params_reported = and {
    paramsCarried(emptyParams),
    not(paramsCarried(noMetaTrace)),
    emptyParams.reportedParams == RPArray,
    noMetaTrace.reportedParams == RPNil,
    emptyParams.reportedParams != noMetaTrace.reportedParams,
    Pool.forall(t =>
      implies(
        t.params == PEmpty,
        and { paramsCarried(t), t.reportedParams == RPArray })),
    Pool.forall(t =>
      implies(
        t.params == PAbsent,
        and { not(paramsCarried(t)), t.reportedParams == RPNil })),
    Pool.exists(t => and { t.params == PEmpty, t.reportedParams == RPArray }),
    Pool.exists(t => and { t.params == PAbsent, t.reportedParams == RPNil }),
    traceState.reportedParams.in(Set(RPNil, RPArray)),
  }

  // I-PARAMS-SHAPE: a params member that is not an array is class 8; a
  // non-string element is the class 8 element clause.
  val i_params_shape = Pool.forall(t =>
    and {
      implies(t.params == PNotArray, classOf(refusalOf(t)) == C8),
      implies(t.params == PNonStringElement, classOf(refusalOf(t)) == C8),
    })

  // I-EXTRAS: members beyond the five are invisible to the decision, and each
  // reported name holds the member's value (the trace-structure clause, "Each key holds the
  // member's value"; the tagged-outcome surface). The refusal of a trace with extras equals the
  // refusal of the same trace with no extras; the reported pair set equals
  // the carried pair set, so the report is total over the carried names and
  // each value is that member's decoded value; and the reported name set is
  // the carried name set. The pool carries a row whose names agree and whose
  // values do not, so the value-carrying clause has a falsifying row.
  val i_extras = and {
    Pool.forall(t =>
      refusalOf(t) == refusalOf(t.with("extras", Set()).with("reported", Set()))),
    Pool.forall(t =>
      implies(extrasValuesAgree(t), reportedExtras(t) == carriedExtras(t))),
    implies(
      extrasValuesAgree(traceState),
      reportedExtras(traceState) == carriedExtras(traceState)),
    extrasValuesAgree(extraMembers),
    extrasValuesAgree(withExtra(okTrace, freshMember)),
    not(extrasValuesAgree(mismatchedExtraValue)),
    Pool.exists(t => not(extrasValuesAgree(t))),
  }

  // The value-carrying half of the `#meta` rule, the sibling of the extras
  // law above: the trace value's `:meta` key holds the `#meta` member's
  // decoded value (the trace-structure clause, the tagged-outcome surface). The carried value is present when the
  // member is present and an object; the report and the carried value are
  // separate fields, so the comparison checks two observables and not a
  // restatement of one. The pool carries a row whose reported value differs,
  // so the clause has a falsifying row. The carried value is invisible to
  // the refusal decision, because it is carried without interpretation (the no-metadata-validation rule).
  pure def metaValueAgrees(t: Trace): bool =
    t.reportedMetaValue == t.traceMetaValue

  val i_trace_meta_value = and {
    Pool.forall(t =>
      refusalOf(t) == refusalOf(
        t.with("traceMetaValue", JVFour).with("reportedMetaValue", JVFour))),
    metaValueAgrees(metaValueOk),
    not(metaValueAgrees(metaValueMismatch)),
    Pool.exists(t => and { t.traceMeta == MOk, not(metaValueAgrees(t)) }),
    Pool.forall(t =>
      implies(
        and { t.traceMeta == MOk, metaValueAgrees(t) },
        accepted(t))),
    implies(
      and { traceState.traceMeta == MOk, metaValueAgrees(traceState) },
      accepted(traceState)),
  }

  // I-CLASS: every trace-structure and params refusal in this file carries a
  // class number; the wire-form lexeme refusals are the class-free ones, and
  // the shape refusals of the same members are classed.
  val i_classed = Pool.forall(t =>
    implies(
      and { refusalOf(t) != RNone, not(refusalOf(t).in(Set(RNonDecimalText, RNonCanonicalText))) },
      classOf(refusalOf(t)) != NoClass))

  // I-POOL-SHAPES: the pool-completeness guard. Every contract shape in the
  // vocabulary has a pool row, and the two not-an-array arms fire on their
  // rows: deleting either arm from `refusalOf`, or deleting either row from
  // the pool, fails this invariant. The pool-completeness guard is the
  // narrowing check: a shape outside the pool is outside the model, and the
  // sibling modules carry the same guard class. The first clause is the
  // state tie: the walked trace is one of the modelled traces.
  val i_pool_shapes = and {
    traceState.in(Pool),
    Pool.exists(t => and { t.vars == VNotArray, refusalOf(t) == RTraceShape }),
    Pool.exists(t => and { t.states == SNotArray, refusalOf(t) == RTraceShape }),
  }

  // I-STATE-EXTRAS-UNBOUNDED: at every trace, one more member name is
  // accepted, carried unread and reported. the trace-structure clause:
  // "Members beyond `vars`, `states`, `loop`, `#meta` and `params` are
  // accepted and carried unread. The reader reports their names as the keys
  // of `:extras`." The run set samples four extra names, so no run reaches
  // the unbounded half. Clause 1 states that the refusal decision does not
  // change. Clause 2 compares the report the decode returns against the
  // carried set: the two sides are separate fields, so a decode that carries
  // a member without reporting its name fails it. A bound that refuses four
  // extra names fails this property; a bound that refuses five passes every
  // cell in the file. The absence of a bound is carried by `refusalOf`,
  // which reads no extras field, and not by this property.
  val i_state_extras_unbounded = and {
    refusalOf(withExtra(traceState, freshMember)) == refusalOf(traceState),
    reportedExtras(withExtra(traceState, freshMember)) ==
      carriedExtras(traceState).union(Set(freshMember)),
    implies(
      extrasValuesAgree(traceState),
      extrasValuesAgree(withExtra(traceState, freshMember))),
  }

  run r_ok = init.then(all { traceState' = okTrace }).expect(accepted(traceState))
  run r_no_meta = init.then(all { traceState' = noMetaTrace }).expect(accepted(traceState))
  run r_empty_params = init.then(all { traceState' = emptyParams }).expect(accepted(traceState))
  // The absent-versus-empty run pair (the trace-structure clause and the API-surface clause, the tagged-outcome surface): an absent
  // params member reports nil, an empty params array reports an empty array,
  // and the two differ.
  run r_params_absent_nil = init.then(all { traceState' = noMetaTrace }).expect(and { accepted(traceState), traceState.reportedParams == RPNil })
  run r_params_empty_array = init.then(all { traceState' = emptyParams }).expect(and { accepted(traceState), traceState.reportedParams == RPArray, traceState.reportedParams != noMetaTrace.reportedParams })
  run r_nonempty_params_data = init.then(all { traceState' = nonEmptyParams }).expect(accepted(traceState))
  run r_params_not_array = init.then(all { traceState' = paramsNumber }).expect(refusalOf(traceState) == RParamsShape)
  run r_params_bad_element = init.then(all { traceState' = paramsBadElement }).expect(refusalOf(traceState) == RParamElement)
  run r_params_empty_element = init.then(all { traceState' = paramsEmptyElement }).expect(accepted(traceState))
  run r_vars_empty = init.then(all { traceState' = varsEmpty }).expect(refusalOf(traceState) == RVarsName)
  run r_vars_bad_element = init.then(all { traceState' = varsBadElement }).expect(refusalOf(traceState) == RTraceShape)
  run r_vars_empty_name = init.then(all { traceState' = varsEmptyName }).expect(refusalOf(traceState) == RVarsName)
  run r_empty_states = init.then(all { traceState' = statesEmpty }).expect(accepted(traceState))
  run r_state_not_object = init.then(all { traceState' = stateNotObject }).expect(refusalOf(traceState) == RStateShape)
  run r_state_omits_var = init.then(all { traceState' = stateOmitsVar }).expect(refusalOf(traceState) == RTraceShape)
  run r_meta_not_object = init.then(all { traceState' = metaNotObject }).expect(refusalOf(traceState) == RTraceShape)
  run r_state_meta_not_object = init.then(all { traceState' = stateMetaNotObject }).expect(refusalOf(traceState) == RStateMeta)
  run r_state_meta_index_not_int = init.then(all { traceState' = stateMetaIndexNotInt }).expect(refusalOf(traceState) == RStateMeta)
  run r_state_meta_index_non_decimal = init.then(all { traceState' = stateMetaIndexNonDecimal }).expect(refusalOf(traceState) == RNonDecimalText)
  run r_state_meta_index_non_canonical = init.then(all { traceState' = stateMetaIndexNonCanonical }).expect(refusalOf(traceState) == RNonCanonicalText)
  run r_loop_not_int = init.then(all { traceState' = loopNotInt }).expect(refusalOf(traceState) == RLoopShape)
  run r_loop_non_decimal = init.then(all { traceState' = loopNonDecimal }).expect(refusalOf(traceState) == RNonDecimalText)
  run r_loop_non_canonical = init.then(all { traceState' = loopNonCanonical }).expect(refusalOf(traceState) == RNonCanonicalText)
  run r_top_not_object = init.then(all { traceState' = topNotObject }).expect(refusalOf(traceState) == RTraceShape)
  run r_vars_missing_object = init.then(all { traceState' = varsMissingObject }).expect(refusalOf(traceState) == RTraceShape)
  run r_states_missing_object = init.then(all { traceState' = statesMissingObject }).expect(refusalOf(traceState) == RTraceShape)
  run r_vars_not_array = init.then(all { traceState' = varsNotArray }).expect(refusalOf(traceState) == RTraceShape)
  run r_states_not_array = init.then(all { traceState' = statesNotArray }).expect(refusalOf(traceState) == RTraceShape)
  run r_extras_empty = init.then(all { traceState' = okTrace }).expect(and { reportedExtras(traceState) == Set(), refusalOf(traceState) == RNone })
  run r_extras_reported = init.then(all { traceState' = extraMembers }).expect(and { reportedExtras(traceState) == Set("alpha", "beta", "gamma"), refusalOf(traceState) == RNone })
  run r_extras_values = init.then(all { traceState' = extraMembers }).expect(extrasValuesAgree(traceState))
  run r_extras_value_mismatch = init.then(all { traceState' = mismatchedExtraValue }).expect(and { not(extrasValuesAgree(traceState)), reportedExtras(traceState) == carriedExtras(traceState) })
  run r_trace_meta_value = init.then(all { traceState' = metaValueOk }).expect(and { metaValueAgrees(traceState), accepted(traceState) })
  // The run reaches four extra names, the largest sample in the file. The
  // carried set and the reported set are asserted separately, so a decode
  // that carries the name without reporting it diverges here.
  run r_state_extras_unbounded = init.then(all { traceState' = withExtra(extraMembers, freshMember) }).expect(and { accepted(traceState), carriedExtras(traceState) == Set("alpha", "beta", "gamma", freshMember), reportedExtras(traceState) == Set("alpha", "beta", "gamma", freshMember) })
}
