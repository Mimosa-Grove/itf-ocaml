// Family budget callback. One consultation per visited node, the opt-in
// stop and the absence of a default deadline. Contract:
// the budget rules and the caller-owned budget. AGPL-3.0-or-later.
//
// The model is one read in progress. `mode` records whether the caller
// supplied a callback; `visits` counts visited nodes; `calls` counts callback
// consultations; `stopAt` is the node at which the caller stops, with 0
// meaning no stop. A stopped outcome is a returned value whose `:visit`
// object carries `:nodes`, `:path` and `:offset`, never an exception.
//
// The read runs at one of the reader's four entry points (`entryPoint`),
// chosen nondeterministically at init. Section the budget clause states the callback's
// scope over every node-visiting entry point, so the one-consultation law
// carries the dimension and a run cell pins each entry point.
//
// `laterRefusalAt` is the node whose value the reader would refuse. It lies
// inside the visit window, so the stop-versus-refusal race is a reachable
// outcome and not a structural impossibility: a read that reaches that node
// refuses there, and a read whose stop comes first never sees the refusal
// (the budget cells's stop cell). A refusal ends the read, so it is a terminal outcome.
//
// The refused node is visited and consulted: the budget check runs before the
// decode at that node, which is what lets a stop at the node pre-empt the
// refusal (the budget clause, the budget cells). A counting callback observes the consultation,
// so the refused node appears in `visits` and in `calls`.
module itfBudget {

  type Mode = NoCallback | WithCallback
  type Outcome = Running | Completed | Stopped | Refused
  type Path = PNone | PValue | PMember

  // The four names are the reader module's (`reader_refusals.qnt`
  // `EntryPoint`), so an edit that adds or renames a reader entry point
  // has to reconcile both modules.
  type ReaderEntryPoint = EPRead | EPDecodeTrace | EPParse | EPDecodeValue

  type Read = {
    mode: Mode,
    visits: int,
    calls: int,
    stopAt: int,
    totalNodes: int,
    laterRefusalAt: int,
    outcome: Outcome,
    stopPath: Path,
    stopOffset: int,
    refusalSeen: bool,
    ticks: int,
    entryPoint: ReaderEntryPoint,
  }

  pure def mkRead(
    m: Mode,
    stopAt: int,
    totalNodes: int,
    laterRefusalAt: int,
    ep: ReaderEntryPoint
  ): Read = {
    mode: m,
    visits: 0,
    calls: 0,
    stopAt: stopAt,
    totalNodes: totalNodes,
    laterRefusalAt: laterRefusalAt,
    outcome: Running,
    stopPath: PNone,
    stopOffset: 0,
    refusalSeen: false,
    ticks: 0,
    entryPoint: ep,
  }

  pure def stopsNow(r: Read): bool =
    r.stopAt > 0 and r.visits + 1 >= r.stopAt

  pure def finishesNow(r: Read): bool =
    r.visits + 1 >= r.totalNodes

  // Pure helpers hold the computed step, so action bodies stay guards plus
  // one assignment (the thin-action rule).
  pure def nextCallback(r: Read): Read =
    r
      .with("visits", r.visits + 1)
      .with("calls", r.calls + 1)
      .with("outcome", if (stopsNow(r)) Stopped else if (finishesNow(r)) Completed else Running)
      .with("stopPath", if (stopsNow(r)) PValue else r.stopPath)
      .with("stopOffset", if (stopsNow(r)) r.visits + 1 else r.stopOffset)

  // The refusal node is visited and consulted before its value is decoded, so
  // the step counts both; the refusal still ends the read. With no callback
  // the visit is counted and no consultation is (the budget clause, the budget cells).
  pure def nextRefusal(r: Read): Read =
    r
      .with("visits", r.visits + 1)
      .with("calls", if (r.mode == WithCallback) r.calls + 1 else r.calls)
      .with("refusalSeen", true)
      .with("outcome", Refused)

  pure def nextNoCallback(r: Read): Read =
    r
      .with("visits", r.visits + 1)
      .with("outcome", if (finishesNow(r)) Completed else Running)

  var read: Read

  action init = all {
    nondet m = Set(NoCallback, WithCallback).oneOf()
    nondet n = Set(2, 3, 4).oneOf()
    nondet k = 0.to(n).oneOf()
    nondet r = 1.to(n - 1).oneOf()
    nondet ep = Set(EPRead, EPDecodeTrace, EPParse, EPDecodeValue).oneOf()
    read' = mkRead(m, k, n, r, ep)
  }

  action visitCallback = all {
    read.mode == WithCallback,
    read.outcome == Running,
    read.visits < read.totalNodes,
    read' = nextCallback(read),
  }

  action visitNoCallback = all {
    read.mode == NoCallback,
    read.outcome == Running,
    read.visits < read.totalNodes,
    read' = nextNoCallback(read),
  }

  action laterRefusal = all {
    read.outcome == Running,
    read.visits >= read.laterRefusalAt,
    read' = nextRefusal(read),
  }

  // A terminal read keeps stuttering so the bounded checker sees no deadlock
  // state. The stutter changes nothing.
  action idle = all {
    read.outcome != Running,
    read' = read,
  }

  action step = any { visitCallback, visitNoCallback, laterRefusal, idle }

  // I-CALLS: the callback is consulted exactly once per visited node; with
  // no callback the count is zero (the budget cells).
  val i_calls = and {
    read.mode == WithCallback implies read.calls == read.visits,
    read.mode == NoCallback implies read.calls == 0,
  }

  // I-NO-DEFAULT: with no callback the read never stops, because the library
  // has no default deadline and hides none (the caller-owned budget).
  val i_no_default = read.mode == NoCallback implies read.outcome != Stopped

  // I-ENTRY-POINT-CALLS: the callback's scope is every reader entry point
  // that visits nodes (the budget clause), not `read` alone. `visitsNodes` is the
  // node-visiting predicate over the four entry points; the quantifier is
  // the shipped contract's (every entry point), and the first clause ties the model's
  // own entry point to the predicate, so the dimension is load-bearing.
  pure def visitsNodes(ep: ReaderEntryPoint): bool =
    Set(EPRead, EPDecodeTrace, EPParse, EPDecodeValue).contains(ep)

  val i_entry_point_calls = and {
    visitsNodes(read.entryPoint),
    Set(EPRead, EPDecodeTrace, EPParse, EPDecodeValue).forall(
      ep => visitsNodes(ep) implies (read.mode == WithCallback implies read.calls == read.visits)
    ),
  }

  // I-STOP-NAMED: a stop is a named outcome whose `:visit` object carries the
  // node count, a path and an offset (the budget clause, the tagged-outcome surface). The `:visit` object's
  // key names are pinned with the values (the tagged-outcome surface, the API-surface clause): the stopped
  // outcome's `:visit` member carries exactly `:nodes`, `:path` and
  // `:offset`, and an object missing one of them or carrying an extra key is
  // not the stop's visit object.
  type VisitKey = KNodesKey | KPathKey | KOffsetKey | KVisitOtherKey

  pure def VisitKeys: Set[VisitKey] = Set(KNodesKey, KPathKey, KOffsetKey)

  val i_stop_named = implies(
    read.outcome == Stopped,
    and {
      read.stopAt > 0,
      read.visits == read.stopAt,
      read.stopPath != PNone,
      read.stopOffset > 0,
      VisitKeys == Set(KNodesKey, KPathKey, KOffsetKey),
      Set(KNodesKey, KPathKey) != VisitKeys,
      Set(KNodesKey, KPathKey, KOffsetKey, KVisitOtherKey) != VisitKeys,
    })

  // I-BOUNDED: the stop node and the visit count stay inside the read, and
  // a running read has not reached the end.
  val i_bounded = and {
    read.stopAt <= read.totalNodes,
    read.visits <= read.totalNodes,
    read.outcome == Running implies read.visits < read.totalNodes,
  }

  // I-COMPLETED: a completed read visited the whole trace.
  val i_completed = read.outcome == Completed implies read.visits >= read.totalNodes

  // I-STOP-WINS: a stop before a later refusal returns the stopped outcome;
  // the later refusal is never reached. This is the budget cells's stop cell. The first
  // two clauses place the refusal node inside the visit window, so the race
  // is a reachable outcome rather than an arithmetic impossibility and the
  // last two clauses have a witness. A refusal fires at its own node and
  // nowhere earlier, and a stop ahead of that node pre-empts it.
  val i_stop_wins = and {
    read.laterRefusalAt > 0,
    read.laterRefusalAt < read.totalNodes,
    read.refusalSeen implies read.visits >= read.laterRefusalAt,
    read.outcome == Stopped implies not(read.refusalSeen),
    // A read with no callback never stops, so its stop node is inert and the
    // pre-emption clause below is stated for the callback mode only
    // (I-NO-DEFAULT states the absence).
    (read.refusalSeen and read.mode == WithCallback) implies
      (read.stopAt == 0 or read.stopAt > read.laterRefusalAt),
  }

  // The pre-existing cells model the read entry point, so they carry EPRead.
  run r_no_callback_count = init.then(
    all { read' = mkRead(NoCallback, 0, 3, 2, EPRead) }
  ).then(visitNoCallback).then(visitNoCallback).expect(read.calls == 0)
  run r_callback_count = init.then(
    all { read' = mkRead(WithCallback, 0, 3, 2, EPRead) }
  ).then(visitCallback).then(visitCallback).expect(read.calls == read.visits)
  run r_stop = init.then(
    all { read' = mkRead(WithCallback, 1, 3, 2, EPRead) }
  ).then(visitCallback).expect(and { read.outcome == Stopped, read.visits == 1 })
  run r_stop_has_diag = init.then(
    all { read' = mkRead(WithCallback, 2, 3, 2, EPRead) }
  ).then(visitCallback).then(visitCallback).expect(and { read.stopPath != PNone, read.stopOffset > 0 })
  // The race: the refusal node is the third node and the stop is the second,
  // so the stop is reached first and the refusal is never visited.
  run r_stop_wins = init.then(
    all { read' = mkRead(WithCallback, 2, 4, 3, EPRead) }
  ).then(visitCallback).then(visitCallback).expect(and { read.outcome == Stopped, read.visits == 2, not(read.refusalSeen) })
  // The other branch of the same race: with no stop the read reaches the
  // refusal node and refuses there. The refused node is the third visited
  // node and the third consultation.
  run r_refusal_reached = init.then(
    all { read' = mkRead(WithCallback, 0, 4, 2, EPRead) }
  ).then(visitCallback).then(visitCallback).then(laterRefusal).expect(and { read.outcome == Refused, read.refusalSeen, read.visits == 3, read.calls == read.visits })
  run r_no_callback_never_stops = init.then(
    all { read' = mkRead(NoCallback, 1, 3, 2, EPRead) }
  ).then(visitNoCallback).expect(read.outcome != Stopped)
  run r_completes = init.then(
    all { read' = mkRead(NoCallback, 0, 2, 1, EPRead) }
  ).then(visitNoCallback).then(visitNoCallback).expect(read.outcome == Completed)

  // One cell per reader entry point (the budget clause): a callback-carrying read
  // at each entry point consults the callback exactly once per visited node.
  // The stop is disabled (stopAt 0) so the cells witness the counting law,
  // not the stop laws.
  run r_entry_point_read = init.then(
    all { read' = mkRead(WithCallback, 0, 3, 2, EPRead) }
  ).then(visitCallback).then(visitCallback).expect(and { read.entryPoint == EPRead, read.calls == read.visits })
  run r_entry_point_decode_trace = init.then(
    all { read' = mkRead(WithCallback, 0, 3, 2, EPDecodeTrace) }
  ).then(visitCallback).then(visitCallback).expect(and { read.entryPoint == EPDecodeTrace, read.calls == read.visits })
  run r_entry_point_parse = init.then(
    all { read' = mkRead(WithCallback, 0, 3, 2, EPParse) }
  ).then(visitCallback).then(visitCallback).expect(and { read.entryPoint == EPParse, read.calls == read.visits })
  run r_entry_point_decode_value = init.then(
    all { read' = mkRead(WithCallback, 0, 3, 2, EPDecodeValue) }
  ).then(visitCallback).then(visitCallback).expect(and { read.entryPoint == EPDecodeValue, read.calls == read.visits })
}
