// itf-ocaml budget callback. One consultation per visited node, the opt-in
// stop, and the absence of a default deadline. Contract: the opt-in budget
// rule, the resource-bound rule and the acceptance cells. AGPL-3.0-or-later.
//
// The model is one read in progress. `mode` records whether the caller
// supplied a callback; `visits` counts visited nodes; `calls` counts callback
// consultations; `stopAt` is the node at which the caller stops, with 0
// meaning no stop. A stopped outcome is a returned value with a node count, a
// path and an offset, never an exception.
//
// `laterRefusalAt` is the node whose value the reader would refuse. It lies
// inside the visit window, so the stop-versus-refusal race is a reachable
// outcome and not a structural impossibility: a read that reaches that node
// refuses there, and a read whose stop comes first never sees the refusal
// (the stop-before-refusal cell). A refusal ends the read, so it is a
// terminal outcome.
module itfBudget {

  type Mode = NoCallback | WithCallback
  type Outcome = Running | Completed | Stopped | Refused
  type Path = PNone | PValue | PMember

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
  }

  pure def mkRead(
    m: Mode,
    stopAt: int,
    totalNodes: int,
    laterRefusalAt: int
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

  pure def nextRefusal(r: Read): Read =
    r.with("refusalSeen", true).with("outcome", Refused)

  pure def nextIdle(r: Read): Read = r.with("ticks", r.ticks + 1)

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
    read' = mkRead(m, k, n, r)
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

  // A terminal read keeps stuttering with a visible counter, so the bounded
  // checker sees no deadlock state; the counter is not a deadline.
  action idle = all {
    read.outcome != Running,
    read' = nextIdle(read),
  }

  action step = any { visitCallback, visitNoCallback, laterRefusal, idle }

  // I-CALLS: the callback is consulted exactly once per visited node; with no
  // callback the count is zero.
  val i_calls = and {
    read.mode == WithCallback implies read.calls == read.visits,
    read.mode == NoCallback implies read.calls == 0,
  }

  // I-NO-DEFAULT: with no callback the read never stops, because v0.1.0 has
  // no hidden deadline.
  val i_no_default = read.mode == NoCallback implies read.outcome != Stopped

  // I-STOP-NAMED: a stop is a named outcome carrying the node count, a path
  // and an offset.
  val i_stop_named = implies(
    read.outcome == Stopped,
    and {
      read.stopAt > 0,
      read.visits == read.stopAt,
      read.stopPath != PNone,
      read.stopOffset > 0,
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
  // the later refusal is never reached. This is the stop-before-refusal cell. The first
  // two clauses place the refusal node inside the visit window, so the race is
  // a reachable outcome rather than an arithmetic impossibility and the last
  // two clauses have a witness. A refusal fires at its own node and nowhere
  // earlier, and a stop ahead of that node pre-empts it.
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

  run r_no_callback_count = init.then(
    all { read' = mkRead(NoCallback, 0, 3, 2) }
  ).then(visitNoCallback).then(visitNoCallback).expect(read.calls == 0)
  run r_callback_count = init.then(
    all { read' = mkRead(WithCallback, 0, 3, 2) }
  ).then(visitCallback).then(visitCallback).expect(read.calls == read.visits)
  run r_stop = init.then(
    all { read' = mkRead(WithCallback, 1, 3, 2) }
  ).then(visitCallback).expect(and { read.outcome == Stopped, read.visits == 1 })
  run r_stop_has_diag = init.then(
    all { read' = mkRead(WithCallback, 2, 3, 2) }
  ).then(visitCallback).then(visitCallback).expect(and { read.stopPath != PNone, read.stopOffset > 0 })
  // The race: the refusal node is the third node and the stop is the second,
  // so the stop is reached first and the refusal is never visited.
  run r_stop_wins = init.then(
    all { read' = mkRead(WithCallback, 2, 4, 3) }
  ).then(visitCallback).then(visitCallback).expect(and { read.outcome == Stopped, read.visits == 2, not(read.refusalSeen) })
  // The other branch of the same race: with no stop the read reaches the
  // refusal node and refuses there.
  run r_refusal_reached = init.then(
    all { read' = mkRead(WithCallback, 0, 4, 2) }
  ).then(visitCallback).then(visitCallback).then(laterRefusal).expect(and { read.outcome == Refused, read.refusalSeen, read.visits == 2, read.calls == read.visits })
  run r_no_callback_never_stops = init.then(
    all { read' = mkRead(NoCallback, 1, 3, 2) }
  ).then(visitNoCallback).expect(read.outcome != Stopped)
  run r_completes = init.then(
    all { read' = mkRead(NoCallback, 0, 2, 1) }
  ).then(visitNoCallback).then(visitNoCallback).expect(read.outcome == Completed)
}
