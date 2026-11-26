# itf-ocaml

Part of the Mimosa Grove family of trace tools.

An OCaml library for reading and writing ITF traces in both directions. ITF is
the Informal Trace Format, a JSON encoding of an execution trace defined by
ADR-015 of the Apalache project. A trace is a sequence of states. Each state
maps declared variable names to values.

The library has no dependency beyond the OCaml standard library. It carries its
own JSON layer with byte offsets and duplicate-member detection, and it keeps
every integer as decimal text.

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

The opam package is `itf-ocaml`; the findlib library it installs is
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

The package is built with dune and needs OCaml 5.3 or later. The opam file names
`ocaml`, `dune` as a build dependency and `odoc` with `with-doc`. It names no
runtime library.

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
duplicate field name, a field name that starts with `#`, and a field set that
another reader branch claims: the exact `tag`/`value` pair when the tag is a
string, the one-key `tag` set, and the `s`/`e`/`c` set in any order other than
shape order. That refusal is `Ambiguous_record_shape` and carries the field
names. An `s`/`e`/`c` record in shape order is constructible.
`Value.record_read`, the reader's construction path, applies the same refusals,
so every construction door into the record form enforces one law.
`Value.variant` and `Value.unserializable` take their text without the UTF-8
check, and the writer refuses text that is not valid UTF-8. Each refusal names
its kind.

### `Itf.Reader`

`Reader.read : ?budget:(visit -> decision) -> string -> outcome` parses and
decodes a trace. The budget callback is opt-in and is consulted once per visited
node. There is no default deadline.

The reader also exposes two lower entry points for callers that work on a parsed
tree:

```ocaml
val decode_value : Json_ast.t -> (Value.t, refusal) result
val decode_trace : Json_ast.t -> (trace, refusal) result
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

The parse stage and the value-decode stage are separate. The parse stage returns
a tree that keeps member order, duplicate names and byte offsets. Each node
carries its JSON path as a parent chain, so a child path costs one allocation and
the slash form is built on demand. The value-decode stage refuses a duplicate
member in every object it decodes. A consumer that ignores a region feeds only
the regions it decodes to the value stage.

### `Itf.Writer`

```ocaml
val write_value : Value.t -> (string, Value.error) result
val write_trace : Reader.trace -> (string, Value.error) result
```

The writer emits canonical bytes. It writes no insignificant whitespace, sorts
set elements and map entries by rendered form, keeps record fields in insertion
order and writes `tag` before `value` in a variant. Every integer is written as
`#bigint` with canonical decimal text. The writer refuses a value outside its
contract instead of repairing it.

## Precision boundary

The v0.1.0 reader refuses every shape that ADR-015 forbids and every shape it
cannot classify. It accepts only the deviations recorded in the ledger.

A refusal names its kind. A refusal whose class belongs to the consumer carries
no class number. The integer-text, null, structural-shape,
ambiguous-record-shape and `#unserializable` value refusals are in that group.
The integer-text and null refusals take their class from the declared type at
the position; the structural and ambiguous-shape rules are type-blind, and the
consumer assigns their class. The anchor consumer, the trace checker that this
library's reader and writer replace, assigns class 11 to the `#unserializable`
value.

## Deviation ledger

The ledger is [docs/deviation-ledger.md](docs/deviation-ledger.md). Each entry
states what the library does, the evidence for it and the reason. The ledger is
closed: an entry outside this list is not a deviation for this library.

## Library name

The opam package is `itf-ocaml`. The public library name is `itf-ocaml.itf`, and
the library component is `itf`. The top-level module is `Itf`, with the
submodules `Value`, `Reader` and `Writer`. External consumers write
`(libraries itf-ocaml.itf)`; in this repository the tests use the internal name
`(libraries itf)`.

The package name and the component name preserve every observable property of
the ruled surface: the opam package is `itf-ocaml`, the module is `Itf`, and the
three submodules are `Value`, `Reader` and `Writer`. The findlib string differs
from the ruled `itf` because dune 3.17 requires a public library name to start
with its package name. A literal public name `itf` under the package `itf-ocaml`
is rejected at the scope check. The acceptance test `opam install itf-ocaml`
holds, and the opam files are generated from `dune-project`.

## Tests

The test suite is self-contained and uses no test framework:

```sh
./run_tests.sh
```

It builds the project, runs each cell group and prints `RESULT: pass`. A runner
that prints no cell output is a failed runner, not a pass.

The suite covers the JSON layer, the value constructors, the reader, the writer
and the budget callback. Every cell prints its own result line.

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
the seven files. The files are the specification set of record; no other Quint
file is in the repository.

## Licence

AGPL-3.0-or-later. The full licence text is in `LICENSE`.

## AI assistance

The code in this repository was written with the assistance of a large language model and reviewed by its maintainer.
