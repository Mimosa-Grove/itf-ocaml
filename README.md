# itf-ocaml

Part of the Mimosa Grove family of trace tools.

An OCaml library that reads and writes ITF traces. ITF is the Informal Trace
Format, a JSON encoding of an execution trace defined by ADR-015 of the
Apalache project. A trace is a sequence of states. Each state maps declared
variable names to values.

The library has no dependency beyond the OCaml standard library. It carries its
own JSON layer with byte offsets and duplicate-member detection. It keeps every
integer as decimal text.

## Why the library exists

The Mimosa Grove trace tools read and write ITF traces. This library is the
OCaml member of the family. It reads a trace into a typed value and writes a
typed value back as canonical trace bytes.

The family shares one value universe of eleven ITF forms. The forms are the
boolean, the string, the `#bigint`, the list, the `#tup`, the `#set` and the
`#map`. The record, the variant, the unit and the `#unserializable` complete
the set.

The library is strict. It refuses every shape that ADR-015 forbids and every
shape it cannot classify. A refusal names the rule it breaks. The library never
repairs an input.

The trace tools form one checking chain. A program records its state at each
step and writes an ITF trace. A checker compares each recorded step with a
specification. [quint-checktrace][checktrace] performs that comparison. The
specification uses [Quint][quint], an executable specification language.

[qocq][qocq] turns the specification into Rocq code. The [Rocq][rocq] kernel
checks that code. The kernel-checked specification provides an auditable
verdict. An accepted trace follows the specification at every step. A refused
trace names the rule it breaks.

[checktrace]: https://github.com/Mimosa-Grove/quint-checktrace
[quint]: https://quint.sh
[qocq]: https://github.com/Mimosa-Grove/qocq
[rocq]: https://rocq-prover.org

## Quick start

Install the package:

```sh
opam install itf-ocaml
```

Load the library and open the top-level module:

```ocaml
#require "itf-ocaml.itf"
open Itf
```

The opam package is `itf-ocaml`. The findlib library it installs is
`itf-ocaml.itf`. A dune project names it in its `libraries` field.

Read a trace and write it back:

```ocaml
let bytes = In_channel.with_open_bin "trace.itf.json" In_channel.input_all in
match Reader.read bytes with
| Reader.Completed trace -> (
    match Writer.write_trace trace with
    | Ok output -> print_string output
    | Error error -> prerr_endline (Value.kind_name error.kind))
| Reader.Refused refusal ->
    prerr_endline (Reader.kind_name refusal.kind)
| Reader.Stopped visit ->
    Printf.eprintf "stopped at %s\n" visit.path
```

A read returns one of three outcomes:

- `Reader.Completed trace` carries the decoded trace.
- `Reader.Refused refusal` carries a named refusal, with a JSON path and a byte
  offset where the input supplies one.
- `Reader.Stopped visit` carries the node count, the JSON path and the byte
  offset of the node at which a budget callback asked to stop.

## Recording a trace from your program

A trace records what your program did. Your program decides when a step ends
and which values to record. The library turns those decisions into valid ITF
bytes.

Three steps cover the whole recording path:

1. After each step, build one `Reader.state`: the variable values as
   `Value.t`, in the order of the declared variable names.
2. Collect the states in order.
3. Build the trace with `Reader.make_trace` and write it with
   `Writer.write_trace`.

A minimal recorder:

```ocaml
open Itf

(* the variables the Quint spec declares, in declaration order *)
let vars = [ "last_command" ]

let states = ref []

(* call after each command completes *)
let record cmd =
  match Value.string cmd with
  | Ok v ->
      let state =
        { Reader.meta = None
        ; Reader.index = None
        ; Reader.values = [ ("last_command", v) ] }
      in
      states := !states @ [ state ]
  | Error e -> prerr_endline (Value.kind_name e.kind)

(* when the program exits *)
let () =
  match Reader.make_trace ~vars ~states:!states () with
  | Ok trace -> (
      match Writer.write_trace trace with
      | Ok bytes ->
          Out_channel.with_open_bin "trace.itf.json"
            (fun ch -> output_string ch bytes)
      | Error e -> prerr_endline (Value.kind_name e.kind))
  | Error r -> prerr_endline (Reader.kind_name r.kind)
```

The values must mirror the variables the spec declares. A spec that declares a
variable `tasks` needs a value named `tasks` in every state, spelled the same
way. The construction functions refuse the forms the reader would refuse, so a
state that builds is a state that round-trips.

Point `quint-checktrace` at the written file to check the recorded run against
the spec.

## Building from source

The package uses dune to build and needs OCaml 5.3 or later. The opam file names
`ocaml` and `dune` as build dependencies and `odoc` with `with-doc`. It names
no runtime library.

## API

The installed library is `itf-ocaml.itf`. Its top-level module is `Itf`.

### `Itf.Value`

`Value.t` is a private type with one constructor per accepted form:

```ocaml
type t = private
  | Bool of bool
  | String of string
  | Bigint of string
  | List of t list
  | Tuple of t list
  | Set of t list
  | Map of (t * t) list
  | Record of (string * t) list
  | Variant of string * t
  | Unit
  | Unserializable of string
```

Construction goes through validated functions. `Value.bigint_of_text` enforces
the `[-][0-9]+` grammar. `Value.string` refuses text that is not valid UTF-8.
`Value.map` refuses an entry that is not a pair. `Value.record` refuses a
duplicate field name, a field name that starts with `#` and a field set that
another reader branch claims. The claimed sets are the exact `tag`/`value`
pair when the tag is a string, the exact `{"tag":"UNIT"}` object and the
`s`/`e`/`c` set in any order other than shape order. A one-member tag object
whose value is anything else stays a record.

`Value.record` reports `Ambiguous_record_shape` and carries the field names. An
`s`/`e`/`c` record in shape order is constructible. `Value.record_read`, the
reader's construction path, applies the same refusals, so every construction
door into the record form enforces one law. `Value.variant` and
`Value.unserializable` take their text without the UTF-8 check, and the writer
refuses text that is not valid UTF-8. Each refusal names its kind.

`Value.equal : t -> t -> bool` compares two values structurally. Records compare
field by field in their order. Sets and maps compare as multisets, so
construction order does not affect equality. A variant compares its tag and its
payload. `Unit` equals `Unit`, and `Unserializable` compares its text.

### `Itf.Reader`

`Reader.read : ?max_depth:int option -> ?budget:(visit -> decision) -> string -> (trace, refusal) outcome`
parses and decodes a trace. The budget callback is opt-in and is consulted once
per visited node. There is no default deadline. The parse and the decode bound
nesting at 1024 nodes. `~max_depth:None` removes the bound.

The reader also exposes two lower entry points for callers that work on a parsed
tree. Both take the same optional budget callback:

```ocaml
val decode_value :
  ?max_depth:int option ->
  ?budget:(visit -> decision) ->
  Json_ast.t ->
  (Value.t, refusal) outcome
val decode_trace :
  ?max_depth:int option ->
  ?budget:(visit -> decision) ->
  Json_ast.t ->
  (trace, refusal) outcome
```

The trace constructor:

```ocaml
val make_trace :
  vars:string list ->
  states:state list ->
  ?loop:string ->
  ?meta:Json_ast.t ->
  ?params:string list ->
  ?extras:(string * Json_ast.t) list ->
  unit ->
  (trace, refusal) result
```

The `trace` type is private. `make_trace` is its only constructor outside the
module, and a read is the other source of a trace. This constructor is the
OCaml-only escape hatch for a program that records its own run. An extras
member name must be valid UTF-8, outside the five reserved names and distinct
from the other extras names. The constructor refuses a name that breaks the
rule, because the writer would emit a document the reader refuses.

The parse entry point is
`Json.parse : ?max_depth:int option -> ?budget:(visit -> decision) -> string -> (Json_ast.t, error) outcome`.
It returns a tree that keeps member order, duplicate names and byte offsets. The
optional budget callback is consulted once per value node during the parse. Each
node carries its JSON path as a parent chain, so a child path costs one
allocation and the slash form is built on demand. The value-decode stage refuses
a duplicate member in every object it decodes. A consumer that ignores a region
feeds only the regions it decodes to the value stage.

### `Itf.Writer`

```ocaml
val write_value :
  ?max_depth:int option -> Value.t -> (string, Value.error) result
val write_trace :
  ?max_depth:int option -> Reader.trace -> (string, Value.error) result
```

The writer emits canonical bytes. It writes no insignificant whitespace. It
sorts set elements and map entries by rendered form. It sorts the trace
object's members, each state object's members and the extras report's members
by rendered form. It keeps record fields in insertion order and writes `tag`
before `value` in a variant. It writes every value-position integer as
`#bigint` with canonical decimal text. The `loop` member and a state
`#meta.index` stay bare JSON integers, as the format requires. The writer
refuses a value outside its contract instead of repairing it. The writer bounds
value nesting at 1024. `~max_depth:None` removes the bound.

## Refusals

A read refusal is a record with four fields.

| field | meaning |
|---|---|
| `kind` | the named rule that the input breaks |
| `path` | the JSON path of the offending node, or `None` |
| `offset` | the byte offset of the offending node, or `None` |
| `text` | the offending text or name where one applies, or `None` |

`Reader.class_number` returns the format class of a kind, or `None` for a
class-free kind. `Reader.kind_name` returns the lower-case name of a kind. A
read returns its refusal as an outcome. A refusal is a returned value, not a
raised exception.

The reader refusal kinds and their classes follow. A kind without a class is
class-free, and the consumer assigns its class at its own position.

- Parse and substrate kinds: `json syntax` (1), `invalid UTF-8` (14),
  `duplicate member` (2), `max-depth`, `cycle`.
- Trace shape kinds: `trace shape` (2), `state shape` (4), `vars name` (15),
  `state meta` (6), `loop shape` (7), `params shape` (8), `params element` (8).
- Hash kinds: `unknown # constructor` (9), `more than one # key` (9),
  `# constructor beside other members` (9), `record field starts with #` (9).
- Value form kinds: `bare JSON number` (10), `#set is not an array` (10),
  `#tup is not an array` (10) and `#map shape` (10). The remaining kinds are
  `#unserializable value` and `null value`.
- Integer text kinds: `non-decimal integer text`, `non-canonical integer text`,
  `integer shape`.
- Structural kind: `ambiguous record shape`.

A construction or write refusal is a `Value.error` record with `kind`, `text`
and `offset`. Its kinds are `non-decimal integer text`, `non-canonical integer
text`, `invalid UTF-8`, `map entry is not a pair` and `duplicate record
field`. The other kinds are `record field starts with #`, `ambiguous record
shape`, `max-depth` and `cycle`. These refusals carry no class number, and the
consumer assigns the class at its own position.

The parse entry point `Json.parse` returns its own error record for a syntax
failure in a `Refused` outcome. `Reader.read` reports a parse failure as
`json syntax` (class 1), `invalid UTF-8` (class 14) or `max-depth`.

## Precision boundary

The reader refuses every shape that ADR-015 forbids and every shape it cannot
classify. It accepts only the deviations recorded in the ledger.

The reader and the writer bound nesting at 1024. A node at or beyond the bound
is refused as `max-depth`, class-free. A container that repeats on the current
path is refused as `cycle`, class-free. The read bound covers the parse stage
and the value-decode stage. The write bound counts value nesting from each
value's root.

A caller that needs unbounded depth passes `~max_depth:None`. The budget
callback is independent of the bound. It still stops the walk, and it does not
replace the bound. A cyclic value cannot be built through the private value
type. The `cycle` refusal covers the parsed-tree inputs the entry points
accept.

A refusal names its kind. A refusal whose class belongs to the consumer carries
no class number. The integer-text, null, structural-shape,
ambiguous-record-shape and `#unserializable` value refusals are in that group.
The integer-text and null refusals take their class from the declared type at
the position. The structural and ambiguous-shape rules are type-blind, and the
consumer assigns their class. The trace checker that this library's reader and
writer replace assigns class 11 to the `#unserializable` value.

## Deviation ledger

The ledger is [docs/deviation-ledger.md](docs/deviation-ledger.md). Each entry
states what the library does, the evidence for it and the reason. The ledger is
closed. An entry outside this list is not a deviation for this library.

## Benchmarks

The bench records the decode cost per node and the budget-callback cost per
node. The methodology uses wall time, one discarded cold run, five measured runs
and a fixture that carries the eleven ITF forms.

The figures are observations on one machine and one build. They do not compare
this library with another implementation.

The machine is an Intel Core Processor (Haswell, no TSX, IBRS) with 4 cores,
12,255,084 KiB of memory and Linux. The toolchain is OCaml 5.3.0, dune 3.25.0
and the release profile. The timer is `Unix.gettimeofday`.

The command is:

```sh
dune exec --profile release bench/bench_decode.exe -- 50000 5
```

The first argument is the cluster count. The second is the number of measured
runs per configuration. The benchmark runs one cold run per configuration and
excludes it. It reports the best of the measured runs and the band from the
lowest to the highest measured run.

The fixture is one trace with a single declared variable named `v`. The value of
`v` is a list of 50,000 clusters. Each cluster carries the eleven forms in one
list. The trace holds 1,450,008 nodes.

| measurement | value |
|---|---|
| plain read, cold run | 0.879577 s |
| plain read, best of 5 | 0.758488 s |
| plain decode cost per node | 523.09 ns |
| plain read band | 0.758488 s to 0.873256 s |
| plain read spread | 0.114768 s |
| read with a `Continue` callback, cold run | 1.609466 s |
| read with a `Continue` callback, best of 5 | 1.400901 s |
| budget read cost per node | 966.13 ns |
| budget read band | 1.400901 s to 1.555323 s |
| callback cost per node | 443.04 ns |

The callback figure is the difference between the two reads divided by the node
count. It includes the visit record and the JSON path built for each
consultation.

The full record, with the machine and toolchain fields, is
[docs/benchmarks.md](docs/benchmarks.md). A fresh run can produce different
figures, because the timer is wall time.

## Library name

The opam package is `itf-ocaml`. The public library name is `itf-ocaml.itf`, and
the library component is `itf`. The top-level module is `Itf`. The three
documented modules are `Value`, `Reader` and `Writer`. The JSON layer is
available as `Json`, `Json_ast` and `Utf8`. External consumers write
`(libraries itf-ocaml.itf)`. In this repository the tests use the internal name
`(libraries itf)`.

The findlib string differs from the component name because dune 3.17 requires a
public library name to start with its package name. Dune rejects a literal
public name `itf` under the package `itf-ocaml` at the scope check. The install
command `opam install itf-ocaml` works, and dune generates the opam files from
`dune-project`.

## Tests

The test suite is self-contained and uses no test framework:

```sh
./run_tests.sh
```

It builds the project, runs each cell group and prints `RESULT: pass`. A runner
that prints no cell output is a failed runner, not a pass.

The suite covers the JSON layer, the value constructors, the reader, the writer
and the budget callback. Every cell prints its own result line.

The corpus binding is optional. Set `ITF_CORPUS_ROOT` to a
[quint-checktrace][checktrace] checkout at the pinned commit, and the suite also
asserts every fixture row and the corpus digest:

```sh
ITF_CORPUS_ROOT=/path/to/quint-checktrace ./run_tests.sh
```

The binding record is [docs/corpus-binding.md](docs/corpus-binding.md).

## Specifications

The specifications are normative and ship with the package. The set is:

- `specs/value_forms.qnt`
- `specs/integer_text.qnt`
- `specs/trace_structure.qnt`
- `specs/reader_refusals.qnt`
- `specs/writer_determinism.qnt`
- `specs/budget.qnt`
- `specs/boundary.qnt`

Each file passes quint-audit (the Mimosa Grove specification linter) and a
bounded quint verify run. The continuous integration jobs run both commands over
the seven files. The files are the specification set of record. No other Quint
file is in the repository.

## Licence

AGPL-3.0-or-later. The full licence text is in `LICENSE`.

## AI assistance

The code in this repository was written with the assistance of a large language model and reviewed by its maintainer.
