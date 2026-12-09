# Corpus binding record

The corpus binding is the acceptance proof. The instrument runs the reader
over every fixture of the pinned corpus. Each row asserts its verdict against
the recorded expected outcome. The run records zero mismatches.

## 1. The pin and the digest

The corpus is quint-checktrace at tag `v0.2.0`, commit `b97f0ed1c`. The tree
holds 143 `.itf.json` fixtures. The corpus digest re-derives from the
enumerated set.

| item | value |
|---|---|
| corpus | quint-checktrace `v0.2.0` |
| commit | `b97f0ed1c` |
| fixtures | 143 |
| corpus digest stated | `3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc` |
| corpus digest derived | `3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc` |
| result | match |

The digest construction is the corpus digest form. Each line is the file's
SHA-256, two spaces and the path relative to the repository root. The lines
sort in byte order. One SHA-256 covers the resulting text with a trailing
newline. The digest covers the `.itf.json` fixture set. The `.expected.json`
files are outside the digest; the count bindings below cover them.

### The pin shape

The pin is a digest reference, not a vendored copy. The instrument reads the
corpus checkout named by its argument or `ITF_CORPUS_ROOT` and recomputes the
digest at every run. The itf-janet binding makes the same choice. The four
criteria:

- More inputs: a vendored copy freezes one state and cannot follow the shared
  corpus; the digest reference re-pins at each corpus change.
- Determinism: the digest turns the checkout's state into one value, so the
  corpus bytes and the run agree by construction.
- Fail-closed: a moved fixture or a missing checkout fails the run. The stated
  and derived digests must match.
- Intrinsic: the record is about one corpus state. The digest names that state
  and nothing else.

The corpus re-pin rule states that the corpus is shared, growing
infrastructure. A vendored 143-fixture copy would duplicate it and go stale.

## 2. The count bindings

The binding asserts the count bindings.

| count | expected | measured |
|---|---|---|
| corpus fixtures | 143 | 143 |
| fixture traces with expected outcomes | 125 | 125 |
| hand-verified fixtures | 8 | 8 |
| producer traces | 10 | 10 |
| bound accepted fixtures | 79 | 79 |
| decode-stage refusals | 63 | 63 |
| bound refusal fixtures | 31 | 31 |
| refusals outside the bound population | 32 | 32 |
| accepted fixtures outside the bound population | 1 | 1 |
| exit-0, exit-1, exit-2 root fixtures | 41, 10, 74 | 41, 10, 74 |

The reference side records 63 refusal rows and 70 accepted rows. The root
expected-outcome set holds 125 files, the hand-verified set 8 files and the
producer-trace set 10 files. The ten producer traces carry no expected
outcome; the reference verdict for them is acceptance by default.

## 3. The excluded rows

The four excluded populations and their rows.

### Consumer-owned (16)

`bigint-chunk-range`, `bigint-e-noncanonical`, `bigint-empty-chunks`,
`bigint-group-count`, `bigint-leading-zero-chunk`, `bigint-negative-exponent`,
`bigint-negative-over-i64`, `bigint-positive-over-i64`,
`bigint-s-negative-zero`, `bigint-s-two-chunk`, `bigint-sign`,
`bigint-too-wide`, `bigint-trailing-zero-chunk`, `bigint-width-mismatch`,
`bigint-width`, `bigint-zero-chunk`.

The boundary rule assigns the i64 bound, the chunk arithmetic and the
canonicalisation to the consumer.

### Out of scope (8)

`class13-int-for-record`, `class13-list-element`, `class13-variant-position`,
`collision-record`, `collision-unit`, `meta-source-absent-strict`,
`meta-source-mismatch-strict`, `meta-source-number-strict`.

The declared-type rows are N1 and the `--strict-source` rows are N3.

### Checker policy (8)

`loop-negative`, `loop-out-of-range`, `ordinal-duplicate`, `ordinal-mismatch`,
`ordinal-partial`, `params-nonempty`, `states-empty`, `unserializable`.

No contract clause covers the verdict.

### Accepted outside (1)

`ignored-duplicates`. The reference accepts it because it leaves an ignored
key uninspected. The duplicate-member rule refuses it as
`duplicate-member`, class 2.

## 4. The per-row table

The table records every fixture's population, reference verdict, library
verdict, write verdict, kind, class and path. The library path column records
the path verbatim. A refused write names its kind. The write column is `-` for
a refused read. The `vars-empty-element` row records the corpus token `vars`
in the reference outcome. The fixture places the empty name at index 1, so the
library path is `vars/1`.

The `forged-path` fixture carries a newline and an injected summary line in
its directory name. The table escapes the newline, so one physical row records
it. The instrument prints that row across two lines.

| fixture | population | reference | actual | write | kind | class | path |
|---|---|---|---|---|---|---|---|
| `apalache-instrumentation.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-10e15-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-10e15.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-9007199254740993-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-9007199254740993.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-999999999999999999-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-999999999999999999.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-beyond-i64-typescript.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-chunk-noncanonical.itf.json` | bound-accepted | accept | ok | refused/non-canonical-integer-text | - | - | `-` |
| `bigint-chunk-range.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-e-noncanonical.itf.json` | excluded-refusal | refuse | ok | refused/non-canonical-integer-text | - | - | `-` |
| `bigint-empty-chunks.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-group-count.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-i64-max-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-i64-max.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-i64-min-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-i64-min.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-ignored-key-fail.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-leading-zero-chunk.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-negative-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-negative-exponent.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-negative-over-i64.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-negative.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-nested.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-positive-over-i64.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-record-shape.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `bigint-s-negative-zero.itf.json` | excluded-refusal | refuse | ok | refused/non-canonical-integer-text | - | - | `-` |
| `bigint-s-noncanonical.itf.json` | bound-refusal | refuse | refused | - | non-decimal-integer-text | - | `states/0/x/s` |
| `bigint-s-two-chunk.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-sign.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-too-wide.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-trailing-zero-chunk.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-width-mismatch.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-width.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigint-zero-chunk.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `bigs-rust.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `class10-bare-number.itf.json` | bound-refusal | refuse | refused | - | bare-number | 10 | `states/0/count` |
| `class10-bigint.itf.json` | bound-refusal | refuse | refused | - | non-decimal-integer-text | - | `states/0/count` |
| `class10-map.itf.json` | bound-refusal | refuse | refused | - | map-shape | 10 | `states/0/m/0` |
| `class10-set.itf.json` | bound-refusal | refuse | refused | - | set-shape | 10 | `states/0/s` |
| `class10-tup.itf.json` | bound-refusal | refuse | refused | - | tuple-shape | 10 | `states/0/t` |
| `class10-variant-tag.itf.json` | bound-refusal | refuse | refused | - | bare-number | 10 | `states/0/v/tag` |
| `class13-int-for-record.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `class13-list-element.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `class13-variant-position.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `class9-record-hash.itf.json` | bound-refusal | refuse | refused | - | record-hash-field | 9 | `states/0/r` |
| `class9-two-hash.itf.json` | bound-refusal | refuse | refused | - | hash-multiple | 9 | `states/0/count` |
| `class9-unknown-hash.itf.json` | bound-refusal | refuse | refused | - | hash-unknown | 9 | `states/0/count` |
| `cli-values.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `collision-record.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `collision-unit.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `const-instance.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `duplicate-members.itf.json` | bound-refusal | refuse | refused | - | duplicate-member | 2 | `states/0/count` |
| `extra-key.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `forged-ignored-key.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `forged-path\nSummary: 1 pass, 0 fail (exit 0)/trace.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `forged-source-meta.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-evaluation-error.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-init-fail.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-mixed.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-pass.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-precedence-scope.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-precedence.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `hand-verified/hand-violation.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `ignored-duplicates.itf.json` | accepted-outside | accept | refused | - | duplicate-member | 2 | `states/0/extra/a` |
| `ignored-malformed-bigint.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `json-garbage.itf.json` | bound-refusal | refuse | refused | - | json-syntax | 1 | `-` |
| `json-top-array.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `` |
| `json-trailing.itf.json` | bound-refusal | refuse | refused | - | json-syntax | 1 | `-` |
| `json-truncated.itf.json` | bound-refusal | refuse | refused | - | json-syntax | 1 | `-` |
| `loop-fail.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `loop-negative.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `loop-out-of-range.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `loop-valid.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `mbt-vars.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `meta-source-absent-strict.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `meta-source-mismatch-strict.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `meta-source-number-strict.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `meta-source-number.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `meta-top-number.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `#meta` |
| `meta-top-string.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `#meta` |
| `missing-variable.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `states/0/count` |
| `nested-instance.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `newline-render.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `ordinal-absent.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `ordinal-duplicate.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `ordinal-mismatch.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `ordinal-noninteger.itf.json` | bound-refusal | refuse | refused | - | state-meta | 6 | `states/0/#meta/index` |
| `ordinal-partial.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `params-empty.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `params-nonempty.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `params-null.itf.json` | bound-refusal | refuse | refused | - | params-shape | 8 | `params` |
| `params-number.itf.json` | bound-refusal | refuse | refused | - | params-shape | 8 | `params` |
| `params-string.itf.json` | bound-refusal | refuse | refused | - | params-shape | 8 | `params` |
| `plain-pass.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `render-shapes.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `render-truncate.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-action-invariant.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-def-invariant.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-export-visible.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-hidden-import.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-invariant-absent.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-main-absent.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-param-val.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-puredef-invariant.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `resolver-temporal-invariant.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `shapes-rust.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `shapes-typescript.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `source-mismatch.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `state-meta-not-object.itf.json` | bound-refusal | refuse | refused | - | state-meta | 6 | `states/0/#meta` |
| `state-not-object.itf.json` | bound-refusal | refuse | refused | - | state-shape | 4 | `states/0` |
| `states-empty.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `states-not-array.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `states` |
| `status-ok-failing.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `status-violation-passing.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `tagged-record.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `text-escapes.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/bigs.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/const-instance.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/lasso.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/nested-instance.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/plain-mbt.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/plain.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/shapes-ts.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/shapes.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/two-instance.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `traces/violating.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `two-instance.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `unit-result.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `unit-tuple-accepted.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `unknown-top-level-fields.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `unserializable.itf.json` | excluded-refusal | refuse | ok | ok/ok | - | - | `-` |
| `utf8-invalid.itf.json` | bound-refusal | refuse | refused | - | invalid-utf8 | 14 | `-` |
| `value-forms.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `variant-accepted.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `vars-all-empty.itf.json` | bound-refusal | refuse | refused | - | vars-name | 15 | `vars/0` |
| `vars-element.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `vars/1` |
| `vars-empty-element.itf.json` | bound-refusal | refuse | refused | - | vars-name | 15 | `vars/1` |
| `vars-empty.itf.json` | bound-refusal | refuse | refused | - | vars-name | 15 | `vars` |
| `vars-not-array.itf.json` | bound-refusal | refuse | refused | - | trace-shape | 2 | `vars` |
| `vars-omits-declared.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |
| `violating-trace.itf.json` | bound-accepted | accept | ok | ok/ok | - | - | `-` |

## 5. The reference re-derivation

The reference checker builds at the pin. Its corpus suite re-derives the
recorded outcomes against the same pin (`b97f0ed1c`) and the same fixture bytes.

- Build: `opam exec -- dune build` in the pinned tree, exit 0.
- Suite: `opam exec -- dune exec test/test_main.exe -- test corpus`, one test
  run, `[OK] corpus decode and metadata`.
- Result: every recorded outcome agrees with the reference decoder.

The itf-janet corpus instrument reproduces the recorded counts and digest
against the pin:

```
COUNTS total=143 bound-accepted=79 bound-refusal=31 excluded-refusal=32 accepted-outside=1
REFERENCE ref-refusal=63 ref-accept=70 expected-files=133 root-expected=125 hand=8 traces=10
EXIT-TRIPLE e0=41 e1=10 e2=74
DIGEST stated=3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc derived=3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc
CORPUS RESULT: pass
```

### The agreement with itf-janet

The two libraries agree on every fixture verdict: 143 of 143. The one row that
differed in 0.2.0, `class13-variant-position`, carries a one-member tag object
whose value is the string `Red`. The 0.2.1 record rule reads that object as a
record, which is the reading itf-janet takes and the reading the family
specification gives (`specs/value_forms.qnt` line 218 and `specs/boundary.qnt`
lines 458 to 464). `reader_refusals.qnt` and `boundary.qnt` still refuse the
exact two-key `tag`/`value` pair with a string tag and the exact
`{"tag":"UNIT"}` object as `ambiguous record shape`; the corpus carries the
first as `collision-record` and the second as `collision-unit`, and the library
accepts both there because both readings resolve before the record rule
(variant and unit).

The path tokens also differ on two bound rows. `class10-map` reports
`states/0/m/0` here and `states/0/m` in itf-janet. The library reports the
offending map entry node. The itf-janet token names the map node.

`missing-variable` reports `states/0/count` here and `/states@0/0` in itf-janet.
The kind and class agree on both rows. The path token is lane-local.

itf-janet records no corpus write verdict, so the write column has no
counterpart in its binding.

## 6. The write leg

The write leg runs on every accepted fixture. The instrument writes the trace,
re-reads the bytes and writes the re-read trace. The verdict is `ok` when the
named state values survive, the re-read completes and the second write is byte
identical.

| write verdict | rows |
|---|---|
| `ok`, round trip `ok` | 108 |
| refused, `non-canonical-integer-text` | 3 |
| other | 0 |

The three refused writes carry non-canonical integer text inside the `{s,e,c}`
shape: `bigint-chunk-noncanonical`, `bigint-e-noncanonical` and
`bigint-s-negative-zero`. The reader preserves that text and the writer refuses
it (the deviation ledger's entry 9). Every other accepted fixture writes and
round-trips.

## 7. Reproduction

The instrument needs the corpus checkout at the pin. Run it from the
repository root:

```sh
opam exec --switch=itf-clean -- dune exec test/test_corpus.exe -- <corpus-root>
```

The instrument prints one row per fixture, the counts lines, the digest pair,
the write counts and `CORPUS END-MARKER`. The suite runs the instrument when
`ITF_CORPUS_ROOT` names the corpus checkout:

```sh
ITF_CORPUS_ROOT=<corpus-root> opam exec --switch=itf-clean -- ./run_tests.sh
```

The negative check: a corpus state off by one fixture fails the instrument.
With `vars-empty.itf.json` removed, the run reports:

```
COUNTS total=142 bound-accepted=79 bound-refusal=30 excluded-refusal=32 accepted-outside=1
DIGEST stated=3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc derived=99b7c5844a15c9cab7f565aa8c63a29e74fc6d9b10f3ae37bd153c2bdaedebdc
MISMATCH counts: total expected 143 got 142
MISMATCH counts: bound refusal expected 31 got 30
MISMATCH digest: stated 3db73d2297a0e78d1d5581655bc30b3cb07b4464633e0765d568eee0d340a9bc derived 99b7c5844a15c9cab7f565aa8c63a29e74fc6d9b10f3ae37bd153c2bdaedebdc
CORPUS RESULT: fail (3 mismatches)
```

The instrument exits non-zero. The pinned state passes.

## 8. Provenance

The corpus's own provenance record is `corpus/PROVENANCE.md` in the
quint-corpus repository. The repository author assembled the corpus to verify
quint-audit 0.1.0 from fixtures that quint-checktrace used. Its first public
home was quint-checktrace, under `test/corpus/corpus/`. quint-checktrace
continues to carry the traces and records that it generated from these entries.
The quint-corpus repository is the corpus's home from the split onward. The
import was byte-identical: the source is quint-checktrace at commit `0607c202`,
subtree `5e1d8cbf24011f0aad0a78b7545289c7142c8f3b`.

The fixture corpus in this binding is the quint-checktrace fixture set at
`v0.2.0`. The two repositories carry different file kinds: quint-corpus carries
`.qnt` specifications, and quint-checktrace carries the `.itf.json` traces and
the `.expected.json` outcome records. The digest in section 1 covers the
`.itf.json` set.
