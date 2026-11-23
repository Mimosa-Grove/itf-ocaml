// itf-ocaml trace structure. The top-level object, vars, states, #meta,
// loop, params, and members beyond the five. Contract: the trace structure
// rules, the class allocation, the state metadata shape rule and params
// carried as data. AGPL-3.0-or-later.
//
// The model is one descriptor per trace. Shape clauses that a declaration
// cannot change belong to the library; the ordinal, range and non-empty
// params clauses belong to the anchor and are scoped out.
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

  type MetaShape = MAbsent | MNotObject | MOk

  type StateMetaShape = SMAbsent | SMNotObject | SMIndexNotInt | SMOk

  type LoopShape = LAbsent | LNotInt | LOk

  type ParamsShape =
    | PAbsent
    | PNotArray
    | PEmpty
    | PEmptyStringElement
    | PNonStringElement
    | PNonEmptyStrings

  type Refusal =
    | RNone
    | RTraceShape
    | RStateShape
    | RVarsName
    | RStateMeta
    | RLoopShape
    | RParamsShape
    | RParamElement

  type ClassNo = C2 | C4 | C6 | C7 | C8 | C15 | NoClass

  // The trace descriptor. `extras` is the member name set the decode carries
  // unread; `reported` is the name set the same decode puts on the parsed
  // trace. Section 6.4 states both observables, so they are separate fields
  // and the contract compares them instead of restating one from the other.
  type Trace = {
    isObject: bool,
    vars: VarsShape,
    states: StatesShape,
    traceMeta: MetaShape,
    stateMeta: StateMetaShape,
    loop: LoopShape,
    params: ParamsShape,
    extras: Set[str],
    reported: Set[str],
  }

  pure def trace(
    isObj: bool,
    v: VarsShape,
    st: StatesShape,
    tm: MetaShape,
    sm: StateMetaShape,
    lp: LoopShape,
    pr: ParamsShape,
    ex: Set[str],
    rep: Set[str]
  ): Trace = {
    isObject: isObj,
    vars: v,
    states: st,
    traceMeta: tm,
    stateMeta: sm,
    loop: lp,
    params: pr,
    extras: ex,
    reported: rep,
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
  // shapes, loop and params.
  pure def refusalOf(t: Trace): Refusal =
    if (not(t.isObject)) RTraceShape
    else if (t.vars == VMissing or t.vars == VNotArray or t.vars == VNonStringElement)
      RTraceShape
    else if (t.vars == VEmpty or t.vars == VEmptyElement) RVarsName
    else if (t.states == SMissing or t.states == SNotArray) RTraceShape
    else if (t.states == SStateNotObject) RStateShape
    else if (t.traceMeta == MNotObject) RTraceShape
    else if (t.stateMeta == SMNotObject or t.stateMeta == SMIndexNotInt) RStateMeta
    else if (t.loop == LNotInt) RLoopShape
    else if (t.params == PNotArray) RParamsShape
    else if (t.params == PNonStringElement) RParamElement
    else RNone

  pure def accepted(t: Trace): bool = refusalOf(t) == RNone

  // The reported extra top-level member names: every member beyond the five
  // is carried unread and its names are reported, so the report is the name
  // set and not a count. The report is read from its own
  // field, which the decode populates, so a comparison against the carried
  // set is a check of two observables and not a restatement of one.
  pure def reportedExtras(t: Trace): Set[str] = t.reported

  // The trace value carries params as data: an empty array is empty data, an
  // array of one or more empty strings is carried unchanged, and a non-empty
  // array of strings is carried unchanged. The anchor refuses a non-empty
  // array at its own layer.
  pure def paramsCarried(t: Trace): bool =
    t.params.in(Set(PEmpty, PEmptyStringElement, PNonEmptyStrings))

  // The member name the unbounded member-set rule adds. It is not one of the
  // sampled names, so the rule reaches past the run set.
  pure def freshMember: str = "delta"

  // One more top-level member name on a trace, for the unbounded rule: the
  // decode carries the member unread and records its name on the report.
  pure def withExtra(t: Trace, name: str): Trace =
    t.with("extras", t.extras.union(Set(name)))
      .with("reported", t.reported.union(Set(name)))

  pure def okTrace: Trace = trace(true, VOk, SOk, MOk, SMOk, LOk, PEmpty, Set(), Set())

  pure def noMetaTrace: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def emptyParams: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PEmpty, Set(), Set())

  pure def nonEmptyParams: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PNonEmptyStrings, Set(), Set())

  pure def paramsNumber: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PNotArray, Set(), Set())

  pure def paramsBadElement: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PNonStringElement, Set(), Set())

  pure def paramsEmptyElement: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PEmptyStringElement, Set(), Set())

  pure def varsEmpty: Trace = trace(true, VEmpty, SOk, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def varsBadElement: Trace = trace(true, VNonStringElement, SOk, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def varsEmptyName: Trace = trace(true, VEmptyElement, SOk, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def statesEmpty: Trace = trace(true, VOk, SEmpty, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def stateNotObject: Trace = trace(true, VOk, SStateNotObject, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def metaNotObject: Trace = trace(true, VOk, SOk, MNotObject, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def stateMetaNotObject: Trace = trace(true, VOk, SOk, MAbsent, SMNotObject, LAbsent, PAbsent, Set(), Set())

  pure def stateMetaBadIndex: Trace = trace(true, VOk, SOk, MAbsent, SMIndexNotInt, LAbsent, PAbsent, Set(), Set())

  pure def loopNotInt: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LNotInt, PAbsent, Set(), Set())

  pure def topNotObject: Trace = trace(false, VMissing, SMissing, MAbsent, SMAbsent, LAbsent, PAbsent, Set(), Set())

  pure def extraMembers: Trace = trace(true, VOk, SOk, MAbsent, SMAbsent, LAbsent, PAbsent, Set("alpha", "beta", "gamma"), Set("alpha", "beta", "gamma"))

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
    metaNotObject,
    stateMetaNotObject,
    stateMetaBadIndex,
    loopNotInt,
    topNotObject,
    extraMembers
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

  // I-VARS-NAME: an empty vars array or an empty name is class 15.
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

  // I-EMPTY-STATES: an empty states array is accepted by the library; class
  // 3 is the anchor's policy.
  val i_empty_states = Pool.forall(t =>
    implies(t.states == SEmpty, refusalOf(t) == RNone))

  // I-TRACE-META: the trace #meta is optional; a present non-object member
  // is class 2.
  val i_trace_meta = Pool.forall(t =>
    and {
      implies(
        and { t.traceMeta == MAbsent, t.isObject, t.vars == VOk, t.states == SOk },
        refusalOf(t) != RTraceShape),
      implies(t.traceMeta == MNotObject, classOf(refusalOf(t)) == C2),
    })

  // I-STATE-META: a state #meta that is not an object, and an index that is
  // not an integer, are the class 6 shape clause.
  val i_state_meta = Pool.forall(t =>
    implies(
      t.stateMeta.in(Set(SMNotObject, SMIndexNotInt)),
      classOf(refusalOf(t)) == C6))

  // I-LOOP: a loop that is present and not an integer is the class 7 shape
  // clause; the range clause stays with the anchor.
  val i_loop = Pool.forall(t =>
    implies(t.loop == LNotInt, classOf(refusalOf(t)) == C7))

  // I-PARAMS-DATA: an empty and a non-empty params array are both accepted
  // by the library and carried as data.
  val i_params_data = Pool.forall(t =>
    implies(paramsCarried(t), and { refusalOf(t) == RNone, accepted(t) }))

  // I-PARAMS-SHAPE: a params member that is not an array is class 8; a
  // non-string element is the class 8 element clause.
  val i_params_shape = Pool.forall(t =>
    and {
      implies(t.params == PNotArray, classOf(refusalOf(t)) == C8),
      implies(t.params == PNonStringElement, classOf(refusalOf(t)) == C8),
    })

  // I-EXTRAS: members beyond the five are invisible to the decision. The
  // refusal of a trace with extras equals the refusal of the same trace with
  // no extras, and the reported name set is the carried name set. The
  // comparison with the extra-free copy is what gives the first conjunct
  // teeth: a model that refused extras would differ from that copy. The name
  // equality compares two fields the decode populates separately, so a decode
  // that reports a count, an empty set, another name or a stale report fails
  // it.
  val i_extras = Pool.forall(t =>
    and {
      refusalOf(t) == refusalOf(t.with("extras", Set())),
      reportedExtras(t) == t.extras,
    })

  // I-CLASSED: every refusal in this file carries a class number. The
  // library's trace-structure refusals are all format facts.
  val i_classed = Pool.forall(t =>
    implies(refusalOf(t) != RNone, classOf(refusalOf(t)) != NoClass))

  // I-STATE-EXTRAS-UNBOUNDED: at every state, one more member name is
  // accepted, carried unread and reported. The contract states:
  // "Members beyond these five are accepted and carried unread, and their
  // names are reported on the parsed trace." "The library does not bound the
  // top-level member set, because ADR-015 does not." The run set samples four
  // extra names, so no run reaches the unbounded half. Clause 1 states that
  // the refusal decision does not change. Clause 2 compares the report the
  // augmented decode returns against the carried set: the two sides are
  // separate fields, so a decode that carries a member without reporting its
  // name fails it. A bound that refuses four extra names fails this property;
  // a bound that refuses five passes every cell in the file. The absence of a
  // bound is carried by `refusalOf`, which reads no extras field, and not by
  // this property.
  val i_state_extras_unbounded = and {
    refusalOf(withExtra(traceState, freshMember)) == refusalOf(traceState),
    reportedExtras(withExtra(traceState, freshMember)) ==
      traceState.extras.union(Set(freshMember)),
  }

  run r_ok = init.then(all { traceState' = okTrace }).expect(accepted(traceState))
  run r_no_meta = init.then(all { traceState' = noMetaTrace }).expect(accepted(traceState))
  run r_empty_params = init.then(all { traceState' = emptyParams }).expect(accepted(traceState))
  run r_nonempty_params_data = init.then(all { traceState' = nonEmptyParams }).expect(accepted(traceState))
  run r_params_not_array = init.then(all { traceState' = paramsNumber }).expect(refusalOf(traceState) == RParamsShape)
  run r_params_bad_element = init.then(all { traceState' = paramsBadElement }).expect(refusalOf(traceState) == RParamElement)
  run r_params_empty_element = init.then(all { traceState' = paramsEmptyElement }).expect(accepted(traceState))
  run r_vars_empty = init.then(all { traceState' = varsEmpty }).expect(refusalOf(traceState) == RVarsName)
  run r_vars_bad_element = init.then(all { traceState' = varsBadElement }).expect(refusalOf(traceState) == RTraceShape)
  run r_vars_empty_name = init.then(all { traceState' = varsEmptyName }).expect(refusalOf(traceState) == RVarsName)
  run r_empty_states = init.then(all { traceState' = statesEmpty }).expect(accepted(traceState))
  run r_state_not_object = init.then(all { traceState' = stateNotObject }).expect(refusalOf(traceState) == RStateShape)
  run r_meta_not_object = init.then(all { traceState' = metaNotObject }).expect(refusalOf(traceState) == RTraceShape)
  run r_state_meta_not_object = init.then(all { traceState' = stateMetaNotObject }).expect(refusalOf(traceState) == RStateMeta)
  run r_state_meta_bad_index = init.then(all { traceState' = stateMetaBadIndex }).expect(refusalOf(traceState) == RStateMeta)
  run r_loop_not_int = init.then(all { traceState' = loopNotInt }).expect(refusalOf(traceState) == RLoopShape)
  run r_top_not_object = init.then(all { traceState' = topNotObject }).expect(refusalOf(traceState) == RTraceShape)
  run r_extras_empty = init.then(all { traceState' = okTrace }).expect(and { reportedExtras(traceState) == Set(), refusalOf(traceState) == RNone })
  run r_extras_reported = init.then(all { traceState' = extraMembers }).expect(and { reportedExtras(traceState) == Set("alpha", "beta", "gamma"), refusalOf(traceState) == RNone })
  // The run reaches four extra names, the largest sample in the file. The
  // carried set and the reported set are asserted separately, so a decode that
  // carries the name without reporting it diverges here.
  run r_state_extras_unbounded = init.then(all { traceState' = withExtra(extraMembers, freshMember) }).expect(and { accepted(traceState), traceState.extras == Set("alpha", "beta", "gamma", freshMember), reportedExtras(traceState) == Set("alpha", "beta", "gamma", freshMember) })
}
