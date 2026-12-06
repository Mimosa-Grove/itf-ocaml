// Family reader refusals. The parse/decode split, the collect-then-order parse pair, the duplicate rule at every decoded depth,
// the shape-selection order against the value-form hash family, the depth
// bound, the total precedence order, the refusal field model and the tagged
// outcome surface. Contract: the value-form rules, the refusal classes,
// the kind order, the duplicate-member rule, the depth bound and the
// collect-then-order rule. AGPL-3.0-or-later.
//
// The model is one decoded region and the facts the reader observes about
// it: which stage produced the refusal, whether the region is decoded at
// all, whether a duplicate member sits in a decoded object, whether a path
// and a byte offset exist, whether the node also satisfies a hash-shape
// condition and the refusal's fields. The ignored-region
// exemption is modelled by the `decoded` flag: a consumer that ignores a
// region feeds only the regions it decodes to the value stage.
module itfReaderRefusals {

  type Stage = EntryStage | ParseStage | DecodeStage

  // The library's refusal kinds, per the refusal-model clause. The format's kinds
  // surface unchanged under the shared field model; the ITF-domain kinds are
  // the library's own additions (the cite-never-restate rule).
  type Refusal =
    | RNone
    | REntry
    | RJsonSyntax
    | RUtf8
    | RMaxDepth
    | RDuplicate
    | RInvalidArgument
    | RNonDecimal
    | RNonCanonical
    | RNullValue
    | RStructural
    | RUnserializableShape
    | RAmbiguousRecord
    // The value-form hash-shape family token: the `#bigint`, `#set`, `#tup`
    // and `#map` shape kinds are `value_forms.qnt`'s; this module cites the
    // family as one token to state the shape-selection order against
    // (the value-form clause, the cite-never-restate rule). It is never selected on the reader path.
    | RHashShape

  // The format-level classes follow the family allocation (the refusal-model clause).
  // The integer-text, null, structural and `#unserializable`-shape refusals
  // are class-free, because the consumer's declared type decides the class
  // and the adopted allocation assigns the `#unserializable` shape no row;
  // `ambiguous record shape` is class-free with them. The corpus expected
  // outcome for `unserializable` names class 11, and the shipped contract marks that
  // label as the consumer's class, not a comparison target. The format kinds the family allocation does not state - `max-depth` and
  // `invalid-argument` - carry no class number here:
  // the no-class rule assigns no class and the allocation has no row for them, so the
  // model asserts none; the family model's own classOf leaves the same
  // kinds without a number. The entry kind follows the same allocation
  // silence. `FreeKinds` is the consumer-assigned class-free set, the kinds
  // whose class the consumer's declared type decides; the four
  // allocation-silence kinds are class-free but not consumer-assigned, so
  // they sit outside it (C-1).
  type ClassNo = C1 | C2 | C9 | C10 | C14 | NoClass

  pure def classOf(r: Refusal): ClassNo =
    if (r == RJsonSyntax) C1
    else if (r == RDuplicate) C2
    else if (r == RUtf8) C14
    else if (r == RStructural) NoClass
    else if (r == RNullValue) NoClass
    else if (r == RNonDecimal) NoClass
    else if (r == RNonCanonical) NoClass
    else if (r == RUnserializableShape) NoClass
    else if (r == RAmbiguousRecord) NoClass
    else if (r == RHashShape) C9
    else NoClass

  // The collect-then-order rule parse model: the parse stage collects the grammar condition and
  // the UTF-8 condition over the whole input, then the total order selects
  // the kind. `json-syntax` precedes `invalid-utf8`, so a document with both
  // defects refuses `json-syntax` (the collect-then-order rule, the kind order,
  // the kind universe). The UTF-8 pre-pass stands as the admitted divergence.
  type ParseDoc = {
    grammarBad: bool,
    utf8Bad: bool,
  }

  pure def parseKindOf(d: ParseDoc): Refusal =
    if (d.grammarBad) RJsonSyntax
    else if (d.utf8Bad) RUtf8
    else RNone

  // The reader-path kinds this module models: the entry refusal, the six
  // format kinds of the reachability split (the refusal-model clause) plus the
  // ITF-domain kinds whose events this file carries. The trace-shape family
  // is `trace_structure` .qnt's, the value-form family's shape rules are
  // `value_forms.qnt`'s, and the construct-stage `ambiguous record shape`
  // refusal is `boundary.qnt`'s; the shared field model applies to every
  // kind.
  pure def ReaderKinds: Set[Refusal] = Set(
    REntry,
    RJsonSyntax,
    RUtf8,
    RMaxDepth,
    RDuplicate,
    RInvalidArgument,
    RNonDecimal,
    RNonCanonical,
    RNullValue,
    RStructural,
    RUnserializableShape,
  )

  // The parse stage's refusal kinds (the format rule and the refusal-model clause): the collect-then-order rule pair,
  // plus the depth refusal the parse stage also carries. The pair's order
  // is settled by the collect-then-order rule (the refusal-model clause); the depth refusal ranks after the pair
  // (the kind order rank 9).
  pure def ParseKinds: Set[Refusal] = Set(RJsonSyntax, RUtf8, RMaxDepth)

  // the kind order's rank order, over the reader-path kinds this model reaches
  // (the refusal-model clause). A lower rank selects when one input satisfies more than
  // one condition, and the shipped contract adopts the kind order's select rule once. The
  // entry refusal is the shipped contract's seventh family (an argument outside the
  // entry point's domain, the refusal-model clause); it ranks before the format pair,
  // because the pipeline reads no input before the entry checks. The
  // format's ranks place the parse pair first, `invalid-argument` sixth,
  // `duplicate-member` eighth and `max-depth` ninth; `invalid-argument`
  // selects at the value stage
  // (the format rule and the refusal-model clause). The ITF-domain free kinds sit behind the
  // format kinds: no format condition competes with them, so the rank
  // they carry is the last one.
  pure def kindRank(r: Refusal): int =
    if (r == REntry) 0
    else if (r == RJsonSyntax) 1
    else if (r == RUtf8) 2
    else if (r == RInvalidArgument) 6
    else if (r == RDuplicate) 8
    else if (r == RMaxDepth) 9
    else 100

  // The shipped contract's rank statement (the refusal-model clause) as the stage chain the
  // library's pipeline implements. The rank statement appears once in the
  // shipped contract; the chain clauses at the bottom of `i_precedence_total` are its
  // model form: entry, parse, trace shape, value form, integer text,
  // construct, gate. The numbering states the reader pipeline's order; the
  // construct and gate stages rank after it, and the cross-pipeline pairs
  // stand unexercised because no input reaches two pipelines' stages at one
  // entry point (C-1).
  type StageRank =
    | SREntry
    | SRParse
    | SRTraceShape
    | SRValueForm
    | SRIntegerText
    | SRConstruct
    | SRGate

  pure def stageRank(s: StageRank): int =
    if (s == SREntry) 0
    else if (s == SRParse) 1
    else if (s == SRTraceShape) 2
    else if (s == SRValueForm) 3
    else if (s == SRIntegerText) 4
    else if (s == SRConstruct) 5
    else 6

  // The depth bound is 1024: nesting at or beyond it is refused
  // containers, and the same rule covers the writer's encode path
  // (the refusal-model clause and the budget clause, the depth bound).
  pure def DepthBound: int = 1024

  // A node's depth and the bound rule: a node at or beyond the bound is
  // refused as max-depth, a node below it is accepted (the depth bound).
  pure def depthRefusal(depth: int): Refusal =
    if (depth >= DepthBound) RMaxDepth else RNone

  // The refusal field model is shared across the format (the format rule):
  // a refusal is a value with `kind`, `path`, `offset` and `text`,
  // plus `offset-first` for a duplicate member.
  type FieldModel = {
    kind: Refusal,
    hasPath: bool,
    hasOffset: bool,
    hasText: bool,
    hasOffsetFirst: bool,
  }

  pure def fieldsOf(kind: Refusal, decoded: bool, dup: bool, isDup: bool): FieldModel = {
    kind: kind,
    hasPath: decoded,
    hasOffset: decoded,
    hasText: kind != RNone,
    hasOffsetFirst: isDup,
  }

  // The later steps of the value-form clause's shape-selection order, after the
  // duplicate-member refusal: the constructor dispatch and the shape and
  // record readings. Each step accepts the node it reads - a variant, a
  // unit, the `{s,e,c}` record and a plain record are all accepted forms -
  // so on a mixed node the duplicate refusal is the only refusal, and it
  // selects before every step (the value-form clause).
  type PostDuplicateStep =
    | FSNone
    | FSConstructor
    | FSShape
    | FSRecord

  type Event = {
    stage: Stage,
    preParse: bool,
    duplicated: bool,
    decoded: bool,
    hasPath: bool,
    hasOffset: bool,
    freeKind: Refusal,
    nodeDepth: int,
    hashShape: bool,
    formStep: PostDuplicateStep,
  }

  pure def event(
    stage: Stage,
    preParse: bool,
    dup: bool,
    decoded: bool,
    path: bool,
    offset: bool,
    free: Refusal,
    depth: int
  ): Event = {
    stage: stage,
    preParse: preParse,
    duplicated: dup,
    decoded: decoded,
    hasPath: path,
    hasOffset: offset,
    freeKind: free,
    nodeDepth: depth,
    hashShape: false,
    formStep: FSNone,
  }

  // The kinds one input satisfies, before the order selects among them. The
  // parse pair and a decode-stage condition can hold together, which is the
  // case the order exists for.
  pure def reached(e: Event): Set[Refusal] =
    Set(
      if (e.preParse)
        (if (e.freeKind == RJsonSyntax) RJsonSyntax else RUtf8)
      else RNone,
      if (depthRefusal(e.nodeDepth) == RMaxDepth) RMaxDepth else RNone,
      if (e.duplicated and e.decoded) RDuplicate else RNone,
      e.freeKind,
    ).exclude(Set(RNone))

  // the kind order's select rule: the first kind in the rank order
  // (the refusal-model clause).
  pure def firstInOrder(ks: Set[Refusal]): Refusal =
    ks.fold(
      RNone,
      (acc, k) =>
        if (acc == RNone) k
        else if (kindRank(k) < kindRank(acc)) k
        else acc)

  // The single refusal kind for an event, selected by the kind order's rank among the
  // kinds the input satisfies (the refusal-model clause). The arms descend the ranks:
  // the entry refusal, then the parse pair, then `invalid-argument`, then
  // `duplicate-member`, then `max-depth`, then the
  // ITF-domain free kinds. An ignored region draws no refusal, because the
  // value stage never sees it (the format rule).
  pure def refusalOf(e: Event): Refusal =
    if (e.stage == EntryStage) REntry
    else if (e.preParse) (if (e.freeKind == RJsonSyntax) RJsonSyntax else RUtf8)
    else if (e.duplicated and not(e.decoded)) RNone
    else if (e.freeKind == RInvalidArgument)
      e.freeKind
    else if (e.duplicated and e.decoded) RDuplicate
    else if (depthRefusal(e.nodeDepth) == RMaxDepth) RMaxDepth
    else e.freeKind

  pure def accepted(e: Event): bool = refusalOf(e) == RNone

  pure def ClassedKinds: Set[Refusal] = Set(
    RJsonSyntax,
    RDuplicate,
    RUtf8,
  )

  pure def FreeKinds: Set[Refusal] = Set(
    RNonDecimal,
    RNonCanonical,
    RNullValue,
    RStructural,
    RUnserializableShape,
    RAmbiguousRecord,
  )

  pure def clean: Event = event(DecodeStage, false, false, true, true, true, RNone, 1)

  pure def duplicateDecoded: Event = event(DecodeStage, false, true, true, true, true, RNone, 1)

  // The mixed input (the value-form clause): one decoded object carrying both a
  // duplicated member and a hash-shape condition. It is the falsifying row
  // for the shape-selection order: the duplicate-member refusal selects,
  // and a model that lets the hash-shape forms select first fails it.
  pure def duplicateWithHashShape: Event =
    duplicateDecoded.with("hashShape", true)

  // The later the value-form clause steps' mixed rows (the value-form clause): one decoded object that
  // carries a duplicated member and also satisfies the constructor dispatch
  // (a variant or a unit), the shape reading (the `{s,e,c}` record) or the
  // record reading. Each row is falsifying for the order: the duplicate
  // refusal selects before the step.
  pure def duplicateWithConstructor: Event =
    duplicateDecoded.with("formStep", FSConstructor)

  pure def duplicateWithShape: Event =
    duplicateDecoded.with("formStep", FSShape)

  pure def duplicateWithRecord: Event =
    duplicateDecoded.with("formStep", FSRecord)

  pure def duplicateIgnored: Event = event(DecodeStage, false, true, false, false, false, RNone, 1)

  pure def duplicateInMeta: Event = event(DecodeStage, false, true, true, true, true, RNone, 2)

  pure def duplicateDeepState: Event = event(DecodeStage, false, true, true, true, true, RNone, 3)

  pure def maxDepthNode: Event = event(DecodeStage, false, false, true, true, true, RNone, DepthBound)

  pure def shallowNode: Event = event(DecodeStage, false, false, true, true, true, RNone, DepthBound - 1)

  pure def nonDecimal: Event = event(DecodeStage, false, false, true, true, true, RNonDecimal, 1)

  pure def nonCanonical: Event = event(DecodeStage, false, false, true, true, true, RNonCanonical, 1)

  pure def nullValue: Event = event(DecodeStage, false, false, true, true, true, RNullValue, 1)

  pure def structural: Event = event(DecodeStage, false, false, true, true, true, RStructural, 1)

  pure def unserializableShape: Event = event(DecodeStage, false, false, true, true, true, RUnserializableShape, 1)

  // The argument refusal. The kind is a value-stage format kind
  // (the format rule and the refusal-model clause): its refused input is the API argument itself,
  // not bytes or a node, so it carries neither a path nor an offset.
  pure def invalidArgument: Event = event(DecodeStage, false, false, false, false, false, RInvalidArgument, 0)

  // The entry refusal: the shipped contract's seventh family, an argument outside
  // the entry point's domain (the refusal-model clause). It fires before the input is
  // read, so it carries no path and no offset.
  pure def entryArgument: Event = event(EntryStage, false, false, false, false, false, REntry, 0)

  // The competing-condition row: one input satisfying two ranked conditions.
  // the kind order's rank selects the refusal, so the order has a witness and not only
  // a statement (the refusal-model clause).
  pure def duplicateAtDepthBound: Event =
    event(DecodeStage, false, true, true, true, true, RNone, DepthBound)

  // The parse-stage events of the collect-then-order rule pair. The kind is the one the total
  // order selects after both conditions are collected (i_parse_pair_d2);
  // the events carry the selected kind. A pre-parse refusal has a byte
  // offset and no JSON path, because it precedes tree construction (the offset rule).
  pure def syntaxError: Event = event(ParseStage, true, false, false, false, true, RJsonSyntax, 0)

  pure def utf8Error: Event = event(ParseStage, true, false, false, false, true, RUtf8, 0)

  // The parse-stage depth refusal (the format rule): a document over the
  // depth bound refuses `max-depth` at the parse stage, with a
  // byte offset and no path, because the bound bites where the tree is
  // built (the depth bound, the offset rule). It ranks after the collect-then-order rule pair (the kind order rank 9). The
  // value stage refuses the same kind (the format rule), so `maxDepthNode`
  // stays.
  pure def parseMaxDepth: Event =
    event(ParseStage, false, false, false, false, true, RNone, DepthBound)

  // The corpus pin descriptor (the corpus pin, the acceptance clause). The counts are one artefact
  // each, and the pin is a SHA-256 over the enumerated fixture set. A
  // missing or stale pin is a refusal, not a warning. The digest is the
  // shipped contract's corpus pin value, not any fixed digest: the binding is the
  // digest itself, and a pin whose recorded digest differs from it is stale.
  // The digest is modelled as a sum type (QL002): `TheAc11Digest` stands for
  // the shipped contract's SHA-256 value
  // `3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc`, and
  // `ADifferentDigest` is any other recorded value.
  type Digest = TheAc11Digest | ADifferentDigest

  type CorpusPin = {
    totalFixtures: int,
    boundRefusals: int,
    boundAccepted: int,
    outsideRefusals: int,
    acceptedOutside: int,
    digest: Digest,
    pinned: bool,
    digestStale: bool,
  }

  pure def pinnedCorpus: CorpusPin = {
    totalFixtures: 143,
    boundRefusals: 31,
    boundAccepted: 79,
    outsideRefusals: 32,
    acceptedOutside: 1,
    digest: TheAc11Digest,
    pinned: true,
    digestStale: false,
  }

  pure def unpinnedCorpus: CorpusPin = {
    totalFixtures: 143,
    boundRefusals: 31,
    boundAccepted: 79,
    outsideRefusals: 32,
    acceptedOutside: 1,
    digest: TheAc11Digest,
    pinned: false,
    digestStale: false,
  }

  pure def staleCorpus: CorpusPin = {
    totalFixtures: 143,
    boundRefusals: 31,
    boundAccepted: 79,
    outsideRefusals: 32,
    acceptedOutside: 1,
    digest: TheAc11Digest,
    pinned: true,
    digestStale: true,
  }

  // A pin whose recorded digest differs from the corpus pin value: stale, refused.
  pure def wrongDigestCorpus: CorpusPin = {
    totalFixtures: 143,
    boundRefusals: 31,
    boundAccepted: 79,
    outsideRefusals: 32,
    acceptedOutside: 1,
    digest: ADifferentDigest,
    pinned: true,
    digestStale: true,
  }

  pure def CorpusPins: Set[CorpusPin] =
    Set(pinnedCorpus, unpinnedCorpus, staleCorpus, wrongDigestCorpus)

  // The pin verdict: a pinned, fresh pin is carried; a missing or stale pin
  // is a refusal (the corpus pin).
  pure def pinCarried(p: CorpusPin): bool = p.pinned and not(p.digestStale)

  pure def Pool: Set[Event] = Set(
    clean,
    duplicateDecoded,
    duplicateWithHashShape,
    duplicateWithConstructor,
    duplicateWithShape,
    duplicateWithRecord,
    duplicateIgnored,
    duplicateInMeta,
    duplicateDeepState,
    maxDepthNode,
    shallowNode,
    nonDecimal,
    nonCanonical,
    nullValue,
    structural,
    unserializableShape,
    invalidArgument,
    entryArgument,
    syntaxError,
    utf8Error,
    parseMaxDepth,
    duplicateAtDepthBound,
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
  // at every decoded depth - the top level, the trace #meta, the states
  // (the format rule). The pool carries rows at depths 1, 2 and 3, so the
  // "every depth" claim has witnesses and a model that bounded the check
  // would leave the deeper rows green but the shallow claim intact; the
  // `refusalOf` order reads `duplicated` with no depth test, which is the
  // unboundedness. A kind the kind order ranks above `duplicate-member` selects first
  // when one input carries both (the refusal-model clause).
  val i_duplicate_decoded = Pool.forall(e =>
    implies(
      and {
        e.duplicated,
        e.decoded,
        depthRefusal(e.nodeDepth) == RNone,
        e.freeKind == RNone or kindRank(e.freeKind) > kindRank(RDuplicate),
      },
      refusalOf(e) == RDuplicate))

  // I-DUPLICATE-BEFORE-HASH: the value-decode shape-selection order selects
  // the duplicate-member refusal before every later step of the value-form clause's
  // order: the hash-shape refusals, the constructor dispatch and the shape
  // and record readings. The hash-shape kinds are `value_forms.qnt`'s;
  // `RHashShape` names the family here and restates no definition (the cite-never-restate rule),
  // and it carries the family's class 9 per the adopted allocation. Each
  // step carries a mixed row. The rows are the order's falsifying rows: one
  // input satisfies the duplicate condition and the step, and the duplicate
  // kind selects.
  val i_duplicate_before_hash = and {
    Pool.forall(e =>
      implies(
        and { e.duplicated, e.decoded, e.hashShape },
        refusalOf(e) == RDuplicate)),
    Pool.exists(e =>
      and { e.duplicated, e.decoded, e.hashShape, refusalOf(e) == RDuplicate }),
    Pool.forall(e =>
      implies(
        and { e.duplicated, e.decoded, e.formStep == FSConstructor },
        refusalOf(e) == RDuplicate)),
    Pool.forall(e =>
      implies(
        and { e.duplicated, e.decoded, e.formStep == FSShape },
        refusalOf(e) == RDuplicate)),
    Pool.forall(e =>
      implies(
        and { e.duplicated, e.decoded, e.formStep == FSRecord },
        refusalOf(e) == RDuplicate)),
    Pool.exists(e =>
      and { e.formStep == FSConstructor, refusalOf(e) == RDuplicate }),
    Pool.exists(e =>
      and { e.formStep == FSShape, refusalOf(e) == RDuplicate }),
    Pool.exists(e =>
      and { e.formStep == FSRecord, refusalOf(e) == RDuplicate }),
    classOf(RHashShape) == C9,
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
  }

  // I-DUPLICATE-IGNORED: a duplicate inside a region the consumer does not
  // decode draws no refusal. The parse stage retains it; the value stage
  // never sees it (the format rule).
  val i_duplicate_ignored = Pool.forall(e =>
    implies(
      and { e.duplicated, not(e.decoded) },
      refusalOf(e) == RNone))

  // I-DUPLICATE-FIELDS: a duplicate refusal carries the shared field model
  // plus `offset-first`, the one kind that names it (the duplicate-member rule, the format rule).
  val i_duplicate_fields = and {
    implies(
      refusalOf(eventState) == RDuplicate,
      and { eventState.hasPath, eventState.hasOffset }),
    Pool.forall(e =>
      implies(
        refusalOf(e) == RDuplicate,
        and { e.hasPath, e.hasOffset })),
    fieldsOf(RDuplicate, true, true, true).hasOffsetFirst,
    not(fieldsOf(RJsonSyntax, true, false, false).hasOffsetFirst),
  }

  // I-DEPTH-BOUND: the bound is the format's 1024; a node at or beyond it
  // is refused as max-depth and a node below it is not, on the reader path
  // and the writer's encode path alike (the budget clause, the depth bound). The pool
  // carries the boundary node itself, so the off-by-one class has a row, and
  // the parse stage carries its own depth refusal (the format rule). A
  // kind the kind order ranks above `max-depth` selects first when one input carries
  // both (the refusal-model clause).
  val i_depth_bound = and {
    implies(
      and {
        depthRefusal(eventState.nodeDepth) == RMaxDepth,
        eventState.freeKind == RNone
          or kindRank(eventState.freeKind) > kindRank(RMaxDepth),
        not(eventState.duplicated and eventState.decoded),
      },
      refusalOf(eventState) == RMaxDepth),
    depthRefusal(DepthBound) == RMaxDepth,
    depthRefusal(DepthBound - 1) == RNone,
    Pool.forall(e =>
      implies(
        and {
          depthRefusal(e.nodeDepth) == RMaxDepth,
          not(e.preParse),
          e.freeKind == RNone or kindRank(e.freeKind) > kindRank(RMaxDepth),
          not(e.duplicated and e.decoded),
        },
        refusalOf(e) == RMaxDepth)),
    Pool.exists(e => refusalOf(e) == RMaxDepth),
    Pool.exists(e =>
      and { e.stage == ParseStage, refusalOf(e) == RMaxDepth }),
  }

  // I-PARSE-PAIR-the collect-then-order rule: the parse stage presents its three kinds alone, and
  // the collect-then-order rule pair's kind is selected by the total order after both conditions
  // are collected: a document with both defects refuses `json-syntax`, the
  // order's head (the collect-then-order rule, the kind order). A model that refused `invalid-utf8` first -
  // the family pre-pass - fails the mixed row. The depth refusal is the
  // third kind: the parse stage carries it and every parse-stage refusal
  // is a `ParseKinds` member (the format rule and the refusal-model clause).
  val i_parse_pair_d2 = and {
    implies(eventState.preParse, refusalOf(eventState).in(ParseKinds)),
    parseKindOf({ grammarBad: true, utf8Bad: true }) == RJsonSyntax,
    parseKindOf({ grammarBad: false, utf8Bad: true }) == RUtf8,
    parseKindOf({ grammarBad: true, utf8Bad: false }) == RJsonSyntax,
    parseKindOf({ grammarBad: false, utf8Bad: false }) == RNone,
    ParseKinds == Set(RJsonSyntax, RUtf8, RMaxDepth),
    Pool.forall(e => implies(e.stage == ParseStage, refusalOf(e).in(ParseKinds))),
    ParseKinds.forall(k =>
      Pool.exists(e => and { e.stage == ParseStage, refusalOf(e) == k })),
  }

  // I-PRECEDENCE-TOTAL: the refusal order is total (the refusal-model clause). The rank
  // statement appears once in the shipped contract; this predicate checks that the
  // kind selected is the kind order's first-ranked kind among the kinds an input
  // satisfies, so an event yields one refusal kind, never a set of reports.
  // The format's ranks decide the overlap cases: the parse pair first,
  // then `invalid-argument`, then `duplicate-member`, then `max-depth`.
  // The shipped contract's cross-stage chain
  // clauses sit at the bottom of this predicate; the per-stage descents live
  // in the sibling modules.
  val i_precedence_total = and {
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
    refusalOf(eventState) == firstInOrder(reached(eventState)),
    Pool.forall(e => refusalOf(e) == firstInOrder(reached(e))),
    Pool.forall(e =>
      implies(
        and { e.duplicated, e.decoded, e.freeKind != RNone },
        kindRank(e.freeKind) > kindRank(RDuplicate)
          implies refusalOf(e) == RDuplicate)),
    Pool.forall(e => implies(e.preParse, not(e.duplicated and e.decoded))),
    Pool.forall(e =>
      implies(
        and { e.duplicated, e.decoded, e.freeKind == RNonDecimal },
        refusalOf(e) == RDuplicate)),
    Pool.forall(e =>
      implies(
        and { not(e.duplicated), e.freeKind != RNone, depthRefusal(e.nodeDepth) == RNone },
        refusalOf(e) == e.freeKind)),
    Pool.forall(e => refusalOf(e).in(ReaderKinds.union(Set(RNone)))),
    ReaderKinds.forall(r => Pool.exists(e => refusalOf(e) == r)),
    stageRank(SREntry) < stageRank(SRParse),
    stageRank(SRParse) < stageRank(SRTraceShape),
    stageRank(SRTraceShape) < stageRank(SRValueForm),
    stageRank(SRValueForm) < stageRank(SRIntegerText),
    stageRank(SRIntegerText) < stageRank(SRConstruct),
    stageRank(SRConstruct) < stageRank(SRGate),
  }

  // I-FREE-EXACT: the consumer-assigned class-free kinds are exactly the
  // FreeKinds set; no classed kind is free and no free kind carries a
  // number (the refusal-model clause, the no-class rule). The entry refusal is class-free by the
  // same allocation silence as the format kinds without allocation
  // rows, and it is not consumer-assigned, so it sits outside FreeKinds.
  // The four allocation-silence kinds carry their NoClass clauses by name,
  // so an edit that attaches a class number to any of them fails the gate
  // (C-1).
  val i_free_exact = and {
    implies(
      refusalOf(eventState).in(FreeKinds),
      classOf(refusalOf(eventState)) == NoClass),
    FreeKinds.forall(r => classOf(r) == NoClass),
    ClassedKinds.forall(r => classOf(r) != NoClass),
    Pool.forall(e =>
      implies(
        refusalOf(e).in(FreeKinds),
        classOf(refusalOf(e)) == NoClass)),
    classOf(REntry) == NoClass,
    classOf(RMaxDepth) == NoClass,
    classOf(RInvalidArgument) == NoClass,
  }

  // I-CLASS-ALLOCATION: the classed reader kinds carry the family
  // allocation's numbers (the refusal-model clause, the refusal cells). The format-level text kinds
  // are json-syntax at C1 and invalid-utf8 at C14, and the duplicate
  // member is the format authority; the two text kinds differ. The law pins the three
  // numbers `classOf` computes and reads the walked event, so a wrong
  // allocation fails it (the refusal cells's classed-kind cell).
  val i_class_allocation = and {
    classOf(RJsonSyntax) == C1,
    classOf(RUtf8) == C14,
    classOf(RDuplicate) == C2,
    classOf(RJsonSyntax) != classOf(RUtf8),
    implies(refusalOf(eventState) == RJsonSyntax, classOf(refusalOf(eventState)) == C1),
    implies(refusalOf(eventState) == RUtf8, classOf(refusalOf(eventState)) == C14),
    implies(refusalOf(eventState) == RDuplicate, classOf(refusalOf(eventState)) == C2),
  }

  // I-PARSE-OFFSET: every parse-stage refusal has a byte offset and no
  // JSON path, because it precedes tree construction (the offset rule): the collect-then-order rule pair
  // and the parse-stage depth refusal alike. The argument kind sits at
  // the value stage (the format rule, the refusal-model clause).
  val i_parse_offset = Pool.forall(e =>
    implies(
      and { e.stage == ParseStage, refusalOf(e) != RNone },
      and { e.hasOffset, not(e.hasPath) }))

  // I-DECODE-PATH: a decode-stage refusal carries a JSON path where the
  // input supplies one. The argument refusal's input is the API argument,
  // not bytes, so it carries none (the format rule, the refusal-model clause).
  val i_decode_path = Pool.forall(e =>
    implies(
      and { e.stage == DecodeStage, refusalOf(e) != RNone },
      if (refusalOf(e) == RInvalidArgument)
        not(e.hasPath)
      else
        e.hasPath))

  // I-DECODE-OFFSET: a decode-stage refusal carries a byte offset as well
  // as the JSON path where the input supplies one, because the format
  // keeps both on every decoded node (the format rule, the offset rule). The argument
  // refusal's input is not a decoded node, so it carries neither.
  val i_decode_offset = Pool.forall(e =>
    implies(
      and { e.stage == DecodeStage, refusalOf(e) != RNone },
      if (refusalOf(e) == RInvalidArgument)
        and { not(e.hasPath), not(e.hasOffset) }
      else
        e.hasOffset))

  // I-ACCEPTED-DIAGNOSTICS: every decoded node carries a JSON path and a
  // byte offset, whether the value stage accepts it or refuses it
  // (the format rule). The antecedent is `decoded`, so an ignored region stays
  // exempt: the consumer never decodes it and no location is kept for it.
  val i_accepted_diagnostics = Pool.forall(e =>
    implies(e.decoded, and { e.hasPath, e.hasOffset }))

  // I-ONE-KIND: an event yields one refusal kind, and every named kind,
  // classed or class-free, is produced by a modelled event. The
  // reachability half has teeth: a pool without a representative for a kind
  // fails it.
  val i_one_kind = and {
    Pool.forall(e => refusalOf(e).in(ReaderKinds.union(Set(RNone)))),
    ReaderKinds.forall(r => Pool.exists(e => refusalOf(e) == r)),
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
  }

  // I-OUTCOME-SURFACE: the tagged outcome surface is fixed (the tagged-outcome surface,
  // the API-surface clause). A read returns one of three outcomes: an accepted trace, a
  // refusal with the shared field model or a stopped outcome with a
  // `:visit` object. Every reader entry point returns a tagged outcome
  // object, and no exception escapes. The model states the partition: every
  // event is exactly accepted or exactly one refusal, and the refusal
  // fields are the shared model's fields.
  val i_outcome_surface = and {
    implies(accepted(eventState), refusalOf(eventState) == RNone),
    Pool.forall(e =>
      implies(accepted(e), refusalOf(e) == RNone)),
    Pool.forall(e =>
      implies(
        not(accepted(e)),
        and {
          refusalOf(e).in(ReaderKinds),
          fieldsOf(refusalOf(e), e.decoded, e.duplicated, e.duplicated).kind == refusalOf(e),
          fieldsOf(refusalOf(e), e.decoded, e.duplicated, e.duplicated).hasText,
        })),
  }

  // the tagged-outcome surface's accepted-outcome surface (the API-surface clause). The value keys are an enum,
  // so the model names the six keys the shipped contract names: an accepted trace
  // value is an object with `:vars`, `:states`, `:loop`, `:meta`, `:params` and
  // `:extras`, and no other key. The `KOtherKey` token exists so a trace
  // value carrying an extra key has a falsifying row.
  type ValueKey =
    | KVarsKey
    | KStatesKey
    | KLoopKey
    | KMetaKey
    | KParamsKey
    | KExtrasKey
    | KOtherKey

  pure def AcceptedTraceKeys: Set[ValueKey] = Set(
    KVarsKey,
    KStatesKey,
    KLoopKey,
    KMetaKey,
    KParamsKey,
    KExtrasKey,
  )

  // A state value in `:states`: one key per state member plus the `:meta`
  // key, and the `index` value under `:meta` is decimal text (the tagged-outcome surface, the no-unrolling rule, the integer-text rule).
  // The state value's `:meta` key holds the state's `#meta` content: the
  // content and its report are separate fields, the same two-observable
  // shape the extras pair carries (the trace-structure clause, the tagged-outcome surface). The content tokens are
  // opaque and compare by identity, the same shape `trace_structure.qnt`'s
  // `JsonValue` carries for the trace `#meta` member.
  type MetaContent = MCOne | MCTwo

  type StateValueSurface = {
    members: int,
    keys: int,
    indexIsText: bool,
    metaContent: MetaContent,
    reportedMetaContent: MetaContent,
  }

  // One accepted outcome's surface: the trace value's key set, one state
  // value, the `:loop` value's form and the absent-member rule. An absent
  // member is nil on the value, so absence and emptiness stay distinct
  // (the trace-structure clause, the tagged-outcome surface).
  type AcceptedSurface = {
    keys: Set[ValueKey],
    state: StateValueSurface,
    loopIsText: bool,
    absentMemberIsNil: bool,
  }

  pure def surfaceConforms(s: AcceptedSurface): bool =
    and {
      s.keys == AcceptedTraceKeys,
      s.state.keys == s.state.members + 1,
      s.state.indexIsText,
      s.state.reportedMetaContent == s.state.metaContent,
      s.loopIsText,
      s.absentMemberIsNil,
    }

  pure def acceptedSurface: AcceptedSurface = {
    keys: AcceptedTraceKeys,
    state: { members: 2, keys: 3, indexIsText: true, metaContent: MCOne, reportedMetaContent: MCOne },
    loopIsText: true,
    absentMemberIsNil: true,
  }

  pure def extraKeySurface: AcceptedSurface =
    acceptedSurface.with("keys", AcceptedTraceKeys.union(Set(KOtherKey)))

  pure def missingKeySurface: AcceptedSurface =
    acceptedSurface.with("keys", AcceptedTraceKeys.exclude(Set(KExtrasKey)))

  pure def stateKeyCountSurface: AcceptedSurface =
    acceptedSurface.with("state", { members: 2, keys: 2, indexIsText: true, metaContent: MCOne, reportedMetaContent: MCOne })

  pure def indexNotTextSurface: AcceptedSurface =
    acceptedSurface.with("state", { members: 2, keys: 3, indexIsText: false, metaContent: MCOne, reportedMetaContent: MCOne })

  // The state whose reported `:meta` content differs from the carried
  // content: the row the value-carrying rule exists for (the trace-structure clause, the tagged-outcome surface).
  pure def stateMetaContentSurface: AcceptedSurface =
    acceptedSurface.with("state", { members: 2, keys: 3, indexIsText: true, metaContent: MCOne, reportedMetaContent: MCTwo })

  pure def loopNotTextSurface: AcceptedSurface =
    acceptedSurface.with("loopIsText", false)

  pure def absentMemberNotNullSurface: AcceptedSurface =
    acceptedSurface.with("absentMemberIsNil", false)

  // I-OUTCOME-KEYS: the accepted outcome's surface facts are pinned, one
  // clause per the tagged-outcome surface sentence (the API-surface clause): the trace value's key list, the
  // state value's one-key-per-member plus `:meta`, the decimal-text `:loop`
  // value and state `:meta.index` value, the absent-member-nil rule and the
  // `:meta` value-carrying fact: the state value's `:meta` key holds the
  // state's `#meta` content, with the `index` value still decimal text.
  // Each clause carries a falsifying row, so the family states the surface
  // and does not restate it.
  val i_outcome_keys = and {
    surfaceConforms(acceptedSurface),
    not(surfaceConforms(missingKeySurface)),
    not(surfaceConforms(extraKeySurface)),
    not(surfaceConforms(stateKeyCountSurface)),
    not(surfaceConforms(indexNotTextSurface)),
    not(surfaceConforms(loopNotTextSurface)),
    not(surfaceConforms(absentMemberNotNullSurface)),
    not(surfaceConforms(stateMetaContentSurface)),
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
  }

  // the tagged-outcome surface's outcome wrapper keys (the API-surface clause): the wrapper's outcome key is
  // `:status` and no other key; the `:status` values are `ok`, `refused`
  // and `stopped`; and the `ok` payload key is `:trace` for `read` and
  // `decode-trace`, `:tree` for `parse` and `:value` for `decode-value`.
  // The keys and values are enums (QL002), so an edit that adds a wrapper
  // key, drops a status value or moves a payload key fails its clause.
  type OutcomeKey = KStatusKey | KOtherOutcomeKey
  type StatusValue = SOk | SRefused | SStopped
  // The two payload-key tokens the tagged-outcome surface's full envelope adds: `:refusal` for the
  // refused outcome and `:visit` for the stopped outcome. The
  // `KOtherPayloadKey` token exists so a refused outcome keyed by any other
  // key has a falsifying row (the `KOtherKey`/`KOtherOutcomeKey` pattern).
  type PayloadKey = KTraceKey | KTreeKey | KValueKey | KRefusalKey | KVisitKey | KOtherPayloadKey
  type EntryPoint = EPRead | EPDecodeTrace | EPParse | EPDecodeValue

  pure def OutcomeKeys: Set[OutcomeKey] = Set(KStatusKey)
  pure def StatusValues: Set[StatusValue] = Set(SOk, SRefused, SStopped)

  pure def okPayloadKey(ep: EntryPoint): PayloadKey =
    if (ep == EPRead or ep == EPDecodeTrace) KTraceKey
    else if (ep == EPParse) KTreeKey
    else KValueKey

  val i_outcome_wrapper = and {
    OutcomeKeys == Set(KStatusKey),
    Set(KStatusKey, KOtherOutcomeKey) != OutcomeKeys,
    StatusValues == Set(SOk, SRefused, SStopped),
    Set(SOk, SRefused) != StatusValues,
    Set(SOk, SStopped) != StatusValues,
    Set(SRefused, SStopped) != StatusValues,
    okPayloadKey(EPRead) == KTraceKey,
    okPayloadKey(EPDecodeTrace) == KTraceKey,
    okPayloadKey(EPParse) == KTreeKey,
    okPayloadKey(EPDecodeValue) == KValueKey,
    not(okPayloadKey(EPRead) == KTreeKey),
    not(okPayloadKey(EPParse) == KTraceKey),
    not(okPayloadKey(EPDecodeValue) == KTraceKey),
    not(okPayloadKey(EPDecodeTrace) == KValueKey),
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
  }

  // the tagged-outcome surface's full outcome envelope (the API-surface clause): the three-outcome subject and
  // the status-to-outcome correspondence. An accepted outcome carries `SOk`
  // and the entry point's `ok` payload key; a refused outcome carries
  // `SRefused` and `KRefusalKey` (`:refusal`); a stopped outcome carries
  // `SStopped` and `KVisitKey` (`:visit`). The keys and values are enums
  // (QL002), so an edit that moves a status or a payload key fails its
  // clause. The correspondence is swept over all four entry points: the
  // accepted arm varies with the entry point, the refused and stopped arms
  // do not, and each arm states all four.
  type ReaderOutcome = OAccepted | ORefused | OStopped

  pure def outcomeStatus(o: ReaderOutcome): StatusValue =
    if (o == OAccepted) SOk
    else if (o == ORefused) SRefused
    else SStopped

  pure def outcomePayloadKey(o: ReaderOutcome, ep: EntryPoint): PayloadKey =
    if (o == OAccepted) okPayloadKey(ep)
    else if (o == ORefused) KRefusalKey
    else KVisitKey

  pure def correspondenceHolds(
    o: ReaderOutcome,
    ep: EntryPoint,
    s: StatusValue,
    k: PayloadKey
  ): bool =
    and { outcomeStatus(o) == s, outcomePayloadKey(o, ep) == k }

  val i_outcome_envelope = and {
    correspondenceHolds(OAccepted, EPRead, SOk, KTraceKey),
    correspondenceHolds(OAccepted, EPDecodeTrace, SOk, KTraceKey),
    correspondenceHolds(OAccepted, EPParse, SOk, KTreeKey),
    correspondenceHolds(OAccepted, EPDecodeValue, SOk, KValueKey),
    correspondenceHolds(ORefused, EPRead, SRefused, KRefusalKey),
    correspondenceHolds(ORefused, EPDecodeTrace, SRefused, KRefusalKey),
    correspondenceHolds(ORefused, EPParse, SRefused, KRefusalKey),
    correspondenceHolds(ORefused, EPDecodeValue, SRefused, KRefusalKey),
    correspondenceHolds(OStopped, EPRead, SStopped, KVisitKey),
    correspondenceHolds(OStopped, EPDecodeTrace, SStopped, KVisitKey),
    correspondenceHolds(OStopped, EPParse, SStopped, KVisitKey),
    correspondenceHolds(OStopped, EPDecodeValue, SStopped, KVisitKey),
    not(correspondenceHolds(OAccepted, EPRead, SRefused, okPayloadKey(EPRead))),
    not(correspondenceHolds(ORefused, EPRead, SRefused, KOtherPayloadKey)),
    not(correspondenceHolds(OStopped, EPRead, SOk, KVisitKey)),
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
  }

  // I-STAGE-COMPOSITION: the four entry points and their stated stage
  // compositions (the API-surface clause; the tagged-outcome surface). `read` runs the entry checks, the parse
  // stage, the trace-shape checks and the value-decode stage; `decode-trace`
  // runs the trace-shape checks and the value-decode stage over a parsed
  // trace object; `parse` runs the parse stage alone; `decode-value` runs the
  // value-decode stage on one node. A shape defect at `decode-trace` refuses
  // with its trace-shape kind, and the accepted outcome carries the tagged-outcome surface trace
  // surface. The one-stage reading (value decode alone) and the `read`
  // composition are both falsifying rows for `decode-trace`.
  type CompStage = CSEntry | CSParse | CSTraceShape | CSDecode

  pure def CompositionEntryPoints: Set[EntryPoint] =
    Set(EPRead, EPDecodeTrace, EPParse, EPDecodeValue)

  pure def stageComposition(ep: EntryPoint): Set[CompStage] =
    if (ep == EPRead) Set(CSEntry, CSParse, CSTraceShape, CSDecode)
    else if (ep == EPDecodeTrace) Set(CSTraceShape, CSDecode)
    else if (ep == EPParse) Set(CSParse)
    else Set(CSDecode)

  val i_stage_composition = and {
    CompositionEntryPoints.size() == 4,
    stageComposition(EPRead) == Set(CSEntry, CSParse, CSTraceShape, CSDecode),
    stageComposition(EPDecodeTrace) == Set(CSTraceShape, CSDecode),
    stageComposition(EPParse) == Set(CSParse),
    stageComposition(EPDecodeValue) == Set(CSDecode),
    CSTraceShape.in(stageComposition(EPDecodeTrace)),
    CSDecode.in(stageComposition(EPDecodeTrace)),
    stageComposition(EPDecodeTrace) != Set(CSDecode),
    stageComposition(EPDecodeTrace) != stageComposition(EPRead),
    stageComposition(EPParse) != stageComposition(EPDecodeValue),
    refusalOf(eventState).in(ReaderKinds.union(Set(RNone))),
  }

  // I-CORPUS-PIN: the corpus pin and the version pins are one artefact each,
  // and a missing or stale pin is a refusal, not a warning (the corpus pin,
  // the acceptance clause). The binding counts are the shipped contract's: 143
  // fixtures, 31 bound refusals, 79 bound accepted, 32 refusals and 1 accepted
  // fixture outside the bound population. The digest is the shipped contract's
  // corpus pin value; a pin whose recorded digest differs from it is stale.
  // A model that let a stale pin ride as a warning fails the row.
  val i_corpus_pin = and {
    eventState.in(Pool),
    pinnedCorpus.totalFixtures == 143,
    pinnedCorpus.boundRefusals == 31,
    pinnedCorpus.boundAccepted == 79,
    pinnedCorpus.outsideRefusals == 32,
    pinnedCorpus.acceptedOutside == 1,
    pinnedCorpus.digest == TheAc11Digest,
    pinnedCorpus.boundRefusals + pinnedCorpus.outsideRefusals == 63,
    pinnedCorpus.boundAccepted + pinnedCorpus.acceptedOutside == 80,
    pinnedCorpus.totalFixtures ==
      pinnedCorpus.boundAccepted + pinnedCorpus.acceptedOutside
        + pinnedCorpus.boundRefusals + pinnedCorpus.outsideRefusals,
    pinCarried(pinnedCorpus),
    not(pinCarried(unpinnedCorpus)),
    not(pinCarried(staleCorpus)),
    not(pinCarried(wrongDigestCorpus)),
    wrongDigestCorpus.digest == ADifferentDigest,
    wrongDigestCorpus.digest != pinnedCorpus.digest,
    CorpusPins.forall(p => pinCarried(p) == and { p.pinned, not(p.digestStale) }),
  }

  run r_clean = init.then(all { eventState' = clean }).expect(accepted(eventState))
  run r_clean_diagnostics = init.then(all { eventState' = clean }).expect(and { eventState.hasPath, eventState.hasOffset })
  run r_dup_decoded = init.then(all { eventState' = duplicateDecoded }).expect(refusalOf(eventState) == RDuplicate)
  run r_dup_ignored = init.then(all { eventState' = duplicateIgnored }).expect(accepted(eventState))
  run r_dup_meta = init.then(all { eventState' = duplicateInMeta }).expect(refusalOf(eventState) == RDuplicate)
  run r_dup_deep_state = init.then(all { eventState' = duplicateDeepState }).expect(refusalOf(eventState) == RDuplicate)
  run r_max_depth = init.then(all { eventState' = maxDepthNode }).expect(refusalOf(eventState) == RMaxDepth)
  run r_shallow = init.then(all { eventState' = shallowNode }).expect(accepted(eventState))
  run r_non_decimal_free = init.then(all { eventState' = nonDecimal }).expect(and { refusalOf(eventState) == RNonDecimal, classOf(refusalOf(eventState)) == NoClass })
  run r_non_canonical_free = init.then(all { eventState' = nonCanonical }).expect(and { refusalOf(eventState) == RNonCanonical, classOf(refusalOf(eventState)) == NoClass })
  run r_null_free = init.then(all { eventState' = nullValue }).expect(and { refusalOf(eventState) == RNullValue, classOf(refusalOf(eventState)) == NoClass })
  run r_structural_free = init.then(all { eventState' = structural }).expect(and { refusalOf(eventState) == RStructural, classOf(refusalOf(eventState)) == NoClass })
  run r_unserializable_shape = init.then(all { eventState' = unserializableShape }).expect(and { refusalOf(eventState) == RUnserializableShape, classOf(refusalOf(eventState)) == NoClass })
  run r_invalid_argument = init.then(all { eventState' = invalidArgument }).expect(and { refusalOf(eventState) == RInvalidArgument, eventState.hasPath == false, eventState.hasOffset == false })
  run r_entry_argument = init.then(all { eventState' = entryArgument }).expect(and { refusalOf(eventState) == REntry, eventState.hasPath == false, eventState.hasOffset == false })
  run r_duplicate_beats_depth = init.then(all { eventState' = duplicateAtDepthBound }).expect(refusalOf(eventState) == RDuplicate)
  run r_duplicate_beats_hash = init.then(all { eventState' = duplicateWithHashShape }).expect(refusalOf(eventState) == RDuplicate)
  run r_duplicate_beats_constructor = init.then(all { eventState' = duplicateWithConstructor }).expect(refusalOf(eventState) == RDuplicate)
  run r_duplicate_beats_shape = init.then(all { eventState' = duplicateWithShape }).expect(refusalOf(eventState) == RDuplicate)
  run r_duplicate_beats_record = init.then(all { eventState' = duplicateWithRecord }).expect(refusalOf(eventState) == RDuplicate)
  run r_pin_fresh = init.then(all { eventState' = clean }).expect(pinCarried(pinnedCorpus))
  run r_pin_missing_refused = init.then(all { eventState' = clean }).expect(not(pinCarried(unpinnedCorpus)))
  run r_pin_stale_refused = init.then(all { eventState' = clean }).expect(not(pinCarried(staleCorpus)))
  run r_pin_wrong_digest_refused = init.then(all { eventState' = clean }).expect(not(pinCarried(wrongDigestCorpus)))
  run r_surface_keys = init.then(all { eventState' = clean }).expect(acceptedSurface.keys == AcceptedTraceKeys)
  run r_surface_state_shape = init.then(all { eventState' = clean }).expect(acceptedSurface.state.keys == acceptedSurface.state.members + 1)
  run r_surface_text = init.then(all { eventState' = clean }).expect(and { acceptedSurface.loopIsText, acceptedSurface.state.indexIsText })
  run r_surface_absent_nil = init.then(all { eventState' = clean }).expect(acceptedSurface.absentMemberIsNil)
  run r_surface_extra_key_refused = init.then(all { eventState' = clean }).expect(not(surfaceConforms(extraKeySurface)))
  // One run cell per outcome, each asserting the status and the payload key
  // (the tagged-outcome surface, the API-surface clause).
  run r_outcome_accepted = init.then(all { eventState' = clean }).expect(and { outcomeStatus(OAccepted) == SOk, outcomePayloadKey(OAccepted, EPRead) == KTraceKey })
  run r_outcome_refused = init.then(all { eventState' = clean }).expect(and { outcomeStatus(ORefused) == SRefused, outcomePayloadKey(ORefused, EPRead) == KRefusalKey })
  run r_outcome_stopped = init.then(all { eventState' = clean }).expect(and { outcomeStatus(OStopped) == SStopped, outcomePayloadKey(OStopped, EPRead) == KVisitKey })
  // The state-surface run cell: the reported `:meta` content equals the
  // carried content (the trace-structure clause, the tagged-outcome surface).
  run r_state_meta_content = init.then(all { eventState' = clean }).expect(and { acceptedSurface.state.reportedMetaContent == acceptedSurface.state.metaContent, acceptedSurface.state.indexIsText })
  // One run cell per direction of the `decode-trace` composition: the
  // trace-shape arm that refuses a shape defect, and the value-decode arm
  // that carries the tagged-outcome surface trace surface (the API-surface clause).
  run r_decode_trace_shape_stage = init.then(all { eventState' = clean }).expect(CSTraceShape.in(stageComposition(EPDecodeTrace)))
  run r_decode_trace_value_stage = init.then(all { eventState' = clean }).expect(CSDecode.in(stageComposition(EPDecodeTrace)))
}
