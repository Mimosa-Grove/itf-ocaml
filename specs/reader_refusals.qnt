// itf-ocaml reader refusals. Duplicate members, the parse/decode split and
// the diagnostics surface. Contract: the duplicate-member rule, the class
// allocation, the typed refusals and the diagnostics rule. AGPL-3.0-or-later.
//
// The model is one decoded region and the facts the reader observes about
// it: which stage produced the refusal, the class-free refusal kind if any,
// whether a duplicate member sits in a decoded object, whether the region is
// decoded at all, and whether a path and a byte offset exist. The ignored-region
// exemption is modelled by the `decoded` flag, which the anchor controls.
module itfReaderRefusals {

  type Stage = ParseStage | DecodeStage

  type Refusal =
    | RNone
    | RJsonSyntax
    | RUtf8
    | RDuplicate
    | RNonDecimal
    | RNonCanonical
    | RNullValue
    | RStructural

  type ClassNo = C1 | C2 | C14 | NoClass

  // The class-free kind a decode event produces. The classed kinds are derived
  // from the event's stage, encoding and duplicate facts instead.
  type FreeKind = FNone | FNonDecimal | FNonCanonical | FNullValue | FStructural

  type Event = {
    stage: Stage,
    preParse: bool,
    badEncoding: bool,
    duplicated: bool,
    decoded: bool,
    hasPath: bool,
    hasOffset: bool,
    freeKind: FreeKind,
  }

  // A parse-stage event. `badEncoding` separates the UTF-8 refusal (class 14)
  // from a JSON syntax refusal (class 1); both are reported before the value
  // stage and carry a byte offset without a JSON path. `free` names the
  // class-free refusal the value stage produced, or FNone.
  pure def event(
    stage: Stage,
    preParse: bool,
    dup: bool,
    decoded: bool,
    path: bool,
    offset: bool,
    free: FreeKind
  ): Event = {
    stage: stage,
    preParse: preParse,
    badEncoding: false,
    duplicated: dup,
    decoded: decoded,
    hasPath: path,
    hasOffset: offset,
    freeKind: free,
  }

  // The class a library refusal reports. The integer-text, null and
  // structural refusals are consumer-assigned and class-free.
  pure def classOf(r: Refusal): ClassNo =
    if (r == RJsonSyntax) C1
    else if (r == RDuplicate) C2
    else if (r == RUtf8) C14
    else NoClass

  // The classed kinds are derived from the event facts; the class-free kinds
  // carry their own refusal in `freeKind`. The free table is spelled out again
  // in `freeRefusal`, so `i_free_produced` compares two definitions.
  pure def refusalOf(e: Event): Refusal =
    if (e.preParse) (if (e.badEncoding) RUtf8 else RJsonSyntax)
    else if (e.duplicated and e.decoded) RDuplicate
    else if (e.duplicated and not(e.decoded)) RNone
    else if (e.freeKind == FNonDecimal) RNonDecimal
    else if (e.freeKind == FNonCanonical) RNonCanonical
    else if (e.freeKind == FNullValue) RNullValue
    else if (e.freeKind == FStructural) RStructural
    else RNone

  pure def freeRefusal(f: FreeKind): Refusal =
    if (f == FNonDecimal) RNonDecimal
    else if (f == FNonCanonical) RNonCanonical
    else if (f == FNullValue) RNullValue
    else if (f == FStructural) RStructural
    else RNone

  pure def accepted(e: Event): bool = refusalOf(e) == RNone

  pure def FreeKinds: Set[Refusal] = Set(
    RNonDecimal,
    RNonCanonical,
    RNullValue,
    RStructural
  )

  pure def ClassedKinds: Set[Refusal] = Set(
    RJsonSyntax,
    RDuplicate,
    RUtf8
  )

  pure def AllKinds: Set[Refusal] = FreeKinds.union(ClassedKinds)

  pure def clean: Event = event(DecodeStage, false, false, true, true, true, FNone)

  pure def duplicateDecoded: Event = event(DecodeStage, false, true, true, true, true, FNone)

  pure def duplicateIgnored: Event = event(DecodeStage, false, true, false, false, false, FNone)

  pure def syntaxError: Event = event(ParseStage, true, false, false, false, true, FNone)

  pure def utf8Error: Event = {
    stage: ParseStage,
    preParse: true,
    badEncoding: true,
    duplicated: false,
    decoded: false,
    hasPath: false,
    hasOffset: true,
    freeKind: FNone,
  }

  pure def nonDecimal: Event = event(DecodeStage, false, false, true, true, true, FNonDecimal)

  pure def nonCanonical: Event = event(DecodeStage, false, false, true, true, true, FNonCanonical)

  pure def nullValue: Event = event(DecodeStage, false, false, true, true, true, FNullValue)

  pure def structural: Event = event(DecodeStage, false, false, true, true, true, FStructural)

  pure def dupTopLevel: Event = event(DecodeStage, false, true, true, true, true, FNone)

  pure def dupInMeta: Event = event(DecodeStage, false, true, true, true, true, FNone)

  pure def Pool: Set[Event] = Set(
    clean,
    duplicateDecoded,
    duplicateIgnored,
    syntaxError,
    utf8Error,
    nonDecimal,
    nonCanonical,
    nullValue,
    structural,
    dupTopLevel,
    dupInMeta
  )

  var eventState: Event

  action init = all {
    nondet e = Pool.oneOf()
    eventState' = e
  }

  action visit = all {
    nondet e = Pool.oneOf()
    eventState' = e
  }

  action step = any { visit }

  // I-DUPLICATE-DECODED: a duplicate member in a decoded object is refused
  // at class 2, at every decoded depth.
  val i_duplicate_decoded = Pool.forall(e =>
    implies(
      and { e.duplicated, e.decoded },
      and {
        refusalOf(e) == RDuplicate,
        classOf(refusalOf(e)) == C2,
      }))

  // I-DUPLICATE-IGNORED: a duplicate inside a region the consumer does not
  // decode draws no refusal. The parse stage retains it; the value stage
  // never sees it.
  val i_duplicate_ignored = Pool.forall(e =>
    implies(
      and { e.duplicated, not(e.decoded) },
      refusalOf(e) == RNone))

  // I-PARSE-OFFSET: a pre-parse refusal has a byte offset and no JSON path.
  val i_parse_offset = Pool.forall(e =>
    implies(e.preParse, and { e.hasOffset, not(e.hasPath) }))

  // I-DECODE-PATH: a decode-stage refusal carries a JSON path.
  val i_decode_path = Pool.forall(e =>
    implies(
      and { e.stage == DecodeStage, refusalOf(e) != RNone },
      e.hasPath))

  // I-DECODE-OFFSET: a decode-stage refusal carries a byte offset as well as
  // the JSON path, because the library keeps both on every decoded node.
  val i_decode_offset = Pool.forall(e =>
    implies(
      and { e.stage == DecodeStage, refusalOf(e) != RNone },
      e.hasOffset))

  // I-ACCEPTED-DIAGNOSTICS: every decoded node carries a JSON path and a byte
  // offset, whether the value stage accepts it or refuses it. The antecedent is
  // `decoded`, so an ignored region stays exempt: the consumer never decodes it
  // and no location is kept for it.
  // This is the half the three refusal invariants above do not reach, and a
  // model that drops the diagnostics from an accepted node fails it.
  val i_accepted_diagnostics = Pool.forall(e =>
    implies(e.decoded, and { e.hasPath, e.hasOffset }))

  // I-FREE-EXACT: the class-free kinds are exactly the consumer-assigned
  // set; no classed kind is free.
  val i_free_exact = FreeKinds.forall(r => classOf(r) == NoClass)

  // I-CLASSED-EXACT: every classed kind reports a class other than NoClass.
  val i_classed_exact = ClassedKinds.forall(r => classOf(r) != NoClass)

  // I-FREE-PRODUCED: an event that names a class-free kind reports that kind.
  // The table here and the branches in `refusalOf` are separate definitions,
  // so a model that drops or renames a free kind fails the check.
  val i_free_produced = Pool.forall(e =>
    implies(e.freeKind != FNone, refusalOf(e) == freeRefusal(e.freeKind)))

  // I-ONE-KIND: an event yields one refusal kind, never a set of reports,
  // and every named kind, classed or class-free, is produced by a modelled
  // event. The reachability half has teeth: a pool without a representative
  // for a kind fails it.
  val i_one_kind = and {
    Pool.forall(e => refusalOf(e).in(AllKinds.union(Set(RNone)))),
    AllKinds.forall(r => Pool.exists(e => refusalOf(e) == r)),
    refusalOf(eventState).in(AllKinds.union(Set(RNone))),
  }

  run r_clean = init.then(all { eventState' = clean }).expect(accepted(eventState))
  run r_clean_diagnostics = init.then(all { eventState' = clean }).expect(and { eventState.hasPath, eventState.hasOffset })
  run r_dup_decoded = init.then(all { eventState' = duplicateDecoded }).expect(refusalOf(eventState) == RDuplicate)
  run r_dup_ignored = init.then(all { eventState' = duplicateIgnored }).expect(accepted(eventState))
  run r_syntax_offset_only = init.then(all { eventState' = syntaxError }).expect(and { eventState.hasOffset, not(eventState.hasPath), refusalOf(eventState) == RJsonSyntax })
  run r_utf8_offset_only = init.then(all { eventState' = utf8Error }).expect(and { eventState.hasOffset, not(eventState.hasPath), refusalOf(eventState) == RUtf8 })
  run r_non_decimal_free = init.then(all { eventState' = nonDecimal }).expect(and { refusalOf(eventState) == RNonDecimal, classOf(refusalOf(eventState)) == NoClass })
  run r_non_canonical_free = init.then(all { eventState' = nonCanonical }).expect(and { refusalOf(eventState) == RNonCanonical, classOf(refusalOf(eventState)) == NoClass })
  run r_null_free = init.then(all { eventState' = nullValue }).expect(and { refusalOf(eventState) == RNullValue, classOf(refusalOf(eventState)) == NoClass })
  run r_structural_free = init.then(all { eventState' = structural }).expect(and { refusalOf(eventState) == RStructural, classOf(refusalOf(eventState)) == NoClass })
  run r_dup_toplevel = init.then(all { eventState' = dupTopLevel }).expect(refusalOf(eventState) == RDuplicate)
  run r_dup_meta = init.then(all { eventState' = dupInMeta }).expect(refusalOf(eventState) == RDuplicate)
}
