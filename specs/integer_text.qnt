// itf-ocaml integer text. The decimal grammar, canonical text, the
// standalone reader refusal, verbatim shape-member text, and the read/write
// asymmetry of the read and write rules. Contract: the integer-text rules and
// the non-canonical write rule. AGPL-3.0-or-later.
//
// A text is modelled by the observable features the scanner reads: the sign,
// the digit count, whether the first digit is a zero, whether the single
// digit is zero, and whether a non-digit character sits in the run. The
// grammar is `[-][0-9]+`. Canonical text is an optional minus and a digit run
// with no leading zero, except the single value 0.
module itfIntegerText {

  type Position = Standalone | ShapeMember

  type Text = {
    hasMinus: bool,
    hasPlus: bool,
    digits: int,
    zeroDigit: bool,
    leadingZero: bool,
    junk: bool,
  }

  type Refusal =
    | RNone
    | RNonDecimal
    | RNonCanonical
    | RShapeMalformed

  // The vocabulary admits the anchor's class 10 for integer text at the value
  // path, so `i_class_free` has a falsifying value: a model that let the
  // library assign the consumer's class fails it.
  type ClassNo = C10 | NoClass

  type MemberForm = MBigInt | MOther

  // One exact three-key object. `memberNonDecimal` is true when a present
  // #bigint member text leaves the grammar; the grammar rule runs before the
  // member-form check.
  type Shape = {
    keys: int,
    sForm: MemberForm,
    eForm: MemberForm,
    cForm: MemberForm,
    cAllBigInts: bool,
    memberNonDecimal: bool,
  }

  pure def txt(
    minus: bool,
    plus: bool,
    digits: int,
    zero: bool,
    leading: bool,
    junk: bool
  ): Text = {
    hasMinus: minus,
    hasPlus: plus,
    digits: digits,
    zeroDigit: zero,
    leadingZero: leading,
    junk: junk,
  }

  // ADR-015's grammar: an optional minus and a digit run.
  pure def grammar(t: Text): bool =
    and {
      not(t.hasPlus),
      not(t.junk),
      t.digits > 0,
    }

  // Canonical text: grammar, no leading zero except the single digit 0, and
  // no negative zero.
  pure def canonical(t: Text): bool =
    and {
      grammar(t),
      not(t.leadingZero),
      not(and { t.hasMinus, t.zeroDigit }),
    }

  pure def readerAccept(t: Text, p: Position): bool =
    if (p == Standalone) canonical(t) else grammar(t)

  pure def readerRefusal(t: Text, p: Position): Refusal =
    if (not(grammar(t))) RNonDecimal
    else if (p == Standalone and not(canonical(t))) RNonCanonical
    else RNone

  // The writer refuses non-canonical input in both positions. It never
  // repairs a value, so an accepted write emits the input text unchanged.
  pure def writerAccept(t: Text, p: Position): bool = canonical(t)

  pure def writerRefusal(t: Text, p: Position): Refusal =
    if (not(grammar(t))) RNonDecimal
    else if (not(canonical(t))) RNonCanonical
    else RNone

  pure def writerOutput(t: Text, p: Position): Text = t

  // The library reports no class for any integer-text refusal. The anchor
  // assigns the class by position; boundary.qnt models
  // the rows: class 10 for text outside the grammar at the member and value
  // paths, class 12 for grammar-valid non-canonical text at an `int`
  // position, and class 13 for the same text at the `str` and record
  // positions.
  pure def classOf(r: Refusal): ClassNo = NoClass

  // The anchor's class for a text this file refuses outside the grammar, at
  // the value path and at the member path. The non-canonical
  // rows need the declared type and are stated in `boundary.qnt`. This table
  // is what makes the layer split a comparison of two definitions over the
  // text pool rather than a single constant.
  pure def anchorClassOf(t: Text): ClassNo =
    if (readerRefusal(t, Standalone) == RNonDecimal) C10 else NoClass

  pure def shapeRefusal(s: Shape): Refusal =
    if (s.memberNonDecimal) RNonDecimal
    else if (s.keys == 3 and (s.sForm != MBigInt or s.eForm != MBigInt or s.cForm != MBigInt or not(s.cAllBigInts)))
      RShapeMalformed
    else RNone

  pure def shapeForwarded(s: Shape): bool = s.keys != 3

  pure def shapeStructurallyValid(s: Shape): bool =
    and {
      s.keys == 3,
      s.sForm == MBigInt,
      s.eForm == MBigInt,
      s.cForm == MBigInt,
      s.cAllBigInts,
      not(s.memberNonDecimal),
    }

  pure def shapeValid: Shape = {
    keys: 3,
    sForm: MBigInt,
    eForm: MBigInt,
    cForm: MBigInt,
    cAllBigInts: true,
    memberNonDecimal: false,
  }

  pure def shapeWrongS: Shape = {
    keys: 3,
    sForm: MOther,
    eForm: MBigInt,
    cForm: MBigInt,
    cAllBigInts: true,
    memberNonDecimal: false,
  }

  pure def shapeMissingKey: Shape = {
    keys: 2,
    sForm: MBigInt,
    eForm: MBigInt,
    cForm: MOther,
    cAllBigInts: false,
    memberNonDecimal: false,
  }

  pure def shapeNonDecimalMember: Shape = {
    keys: 3,
    sForm: MBigInt,
    eForm: MBigInt,
    cForm: MBigInt,
    cAllBigInts: true,
    memberNonDecimal: true,
  }

  // Canonical spellings.
  pure def tZero: Text = txt(false, false, 1, true, false, false)
  pure def tOne: Text = txt(false, false, 1, false, false, false)
  pure def tNegOne: Text = txt(true, false, 1, false, false, false)
  pure def tLong: Text = txt(true, false, 19, false, false, false)
  // Spellings inside the grammar that are not canonical.
  pure def tLeadingZero: Text = txt(false, false, 2, false, true, false)
  pure def tTwoZeros: Text = txt(false, false, 2, true, true, false)
  pure def tNegZero: Text = txt(true, false, 1, true, false, false)
  pure def tChunkLeading: Text = txt(false, false, 2, false, true, false)
  pure def tChunkPadded: Text = txt(false, false, 14, false, true, false)
  // Spellings outside the grammar.
  pure def tPlus: Text = txt(false, true, 1, false, false, false)
  pure def tJunk: Text = txt(false, false, 2, false, false, true)
  pure def tEmpty: Text = txt(false, false, 0, false, false, false)

  pure def TextPool: Set[Text] = Set(
    tZero,
    tOne,
    tNegOne,
    tLong,
    tLeadingZero,
    tTwoZeros,
    tNegZero,
    tChunkLeading,
    tChunkPadded,
    tPlus,
    tJunk,
    tEmpty
  )

  pure def Shapes: Set[Shape] = Set(
    shapeValid,
    shapeWrongS,
    shapeMissingKey,
    shapeNonDecimalMember
  )

  var text: Text

  action init = all {
    nondet t = TextPool.oneOf()
    text' = t
  }

  action visit = all {
    nondet t = TextPool.oneOf()
    text' = t
  }

  action step = any { visit }

  // I-GRAMMAR-CANONICAL: canonical text is inside the grammar.
  val i_grammar_canonical = TextPool.forall(t =>
    implies(canonical(t), grammar(t)))

  // I-READER-STANDALONE: the standalone reader accepts exactly canonical
  // text and refuses every other grammar-valid spelling.
  val i_reader_standalone = TextPool.forall(t =>
    readerAccept(t, Standalone) == canonical(t))

  // I-READER-MEMBER: the reader checks the grammar only inside {s,e,c},
  // and preserves the member text verbatim.
  val i_reader_member = TextPool.forall(t =>
    readerAccept(t, ShapeMember) == grammar(t))

  // I-WRITER: the writer accepts exactly canonical text in both positions.
  val i_writer = TextPool.forall(t =>
    and {
      writerAccept(t, Standalone) == canonical(t),
      writerAccept(t, ShapeMember) == canonical(t),
    })

  // I-WRITER-SUBSET: an accepted write is always an accepted read.
  val i_writer_subset = TextPool.forall(t =>
    implies(
      writerAccept(t, ShapeMember),
      readerAccept(t, ShapeMember)))

  // I-ASYMMETRY: an accepted read is not automatically writable. This is
  // ledger entry 9: an accepted trace with such member text has no write.
  val i_asymmetry = TextPool.exists(t =>
    and { readerAccept(t, ShapeMember), not(writerAccept(t, ShapeMember)) })

  // I-NO-REWRITE: the writer emits the input text unchanged.
  val i_no_rewrite = TextPool.forall(t =>
    implies(writerAccept(t, ShapeMember), writerOutput(t, ShapeMember) == t))

  // I-CLASS-FREE: every integer-text refusal carries no class number, and the
  // class-free report is observed on the inputs that refuse. The pool supplies
  // the producing texts, so a model that reports the consumer's class fails on
  // a text outside the grammar, and a pool that lost its refusing texts fails
  // too. The last conjunct checks the other side of the layer split: the
  // anchor's row for the same text is class 10.
  val i_class_free = and {
    classOf(readerRefusal(text, Standalone)) == NoClass,
    TextPool.forall(t =>
      and {
        classOf(readerRefusal(t, Standalone)) == NoClass,
        classOf(readerRefusal(t, ShapeMember)) == NoClass,
        classOf(writerRefusal(t, ShapeMember)) == NoClass,
      }),
    TextPool.exists(t =>
      and {
        readerRefusal(t, Standalone) != RNone,
        classOf(readerRefusal(t, Standalone)) == NoClass,
      }),
    TextPool.exists(t =>
      and {
        readerRefusal(t, ShapeMember) != RNone,
        classOf(readerRefusal(t, ShapeMember)) == NoClass,
      }),
    TextPool.forall(t =>
      implies(
        readerRefusal(t, Standalone) == RNonDecimal,
        anchorClassOf(t) == C10)),
  }

  // I-GRAMMAR-SIGN: a plus sign leaves the grammar.
  val i_grammar_sign = TextPool.forall(t =>
    implies(t.hasPlus, not(grammar(t))))

  // I-GRAMMAR-JUNK: a non-digit in the run leaves the grammar.
  val i_grammar_junk = TextPool.forall(t =>
    implies(t.junk, not(grammar(t))))

  // I-SHAPE-FORWARD: an object that is not the exact three-key shape is a
  // record and draws no shape refusal.
  val i_shape_forward = Shapes.forall(s =>
    implies(shapeForwarded(s), shapeRefusal(s) == RNone))

  // I-SHAPE-STRUCTURE: a present member with the wrong JSON form is the
  // structural refusal, and it is class-free in the library.
  val i_shape_structure = Shapes.forall(s =>
    implies(
      and { s.keys == 3, not(shapeStructurallyValid(s)), not(s.memberNonDecimal) },
      and {
        shapeRefusal(s) == RShapeMalformed,
        classOf(shapeRefusal(s)) == NoClass,
      }))

  // I-SHAPE-ORDER: non-decimal member text is the grammar refusal, never
  // structural malformation.
  val i_shape_order = Shapes.forall(s =>
    implies(s.memberNonDecimal, shapeRefusal(s) == RNonDecimal))

  // I-SHAPE-VALID: the structurally valid exact shape is accepted and keeps
  // its member text (the decision surface has no rewrite step).
  val i_shape_valid = Shapes.forall(s =>
    implies(shapeStructurallyValid(s), shapeRefusal(s) == RNone))

  run r_zero = init.then(all { text' = tZero }).expect(readerAccept(text, Standalone))
  run r_leading_zero_standalone = init.then(all { text' = tLeadingZero }).expect(readerRefusal(text, Standalone) == RNonCanonical)
  run r_neg_zero_standalone = init.then(all { text' = tNegZero }).expect(readerRefusal(text, Standalone) == RNonCanonical)
  run r_plus_non_decimal = init.then(all { text' = tPlus }).expect(readerRefusal(text, Standalone) == RNonDecimal)
  run r_junk_non_decimal = init.then(all { text' = tJunk }).expect(readerRefusal(text, ShapeMember) == RNonDecimal)
  run r_non_decimal_class_split = init.then(all { text' = tPlus }).expect(and { readerRefusal(text, Standalone) == RNonDecimal, classOf(readerRefusal(text, Standalone)) == NoClass, anchorClassOf(text) == C10 })
  run r_chunk_leading_member_read = init.then(all { text' = tChunkLeading }).expect(readerAccept(text, ShapeMember))
  run r_chunk_leading_member_write = init.then(all { text' = tChunkLeading }).expect(writerRefusal(text, ShapeMember) == RNonCanonical)
  run r_chunk_padded_member_read = init.then(all { text' = tChunkPadded }).expect(readerAccept(text, ShapeMember))
  run r_neg_zero_member_write = init.then(all { text' = tNegZero }).expect(writerRefusal(text, ShapeMember) == RNonCanonical)
  run r_shape_valid = init.then(all { text' = tZero }).expect(shapeRefusal(shapeValid) == RNone)
  run r_shape_wrong_s = init.then(all { text' = tZero }).expect(shapeRefusal(shapeWrongS) == RShapeMalformed)
  run r_shape_missing_key_forwarded = init.then(all { text' = tZero }).expect(shapeRefusal(shapeMissingKey) == RNone)
  run r_shape_non_decimal_member = init.then(all { text' = tZero }).expect(shapeRefusal(shapeNonDecimalMember) == RNonDecimal)
}
