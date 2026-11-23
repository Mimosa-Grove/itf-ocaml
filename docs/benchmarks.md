# Benchmarks

These figures record the decode cost per node and the budget-callback cost per
node for version 0.1.0. They are one-run observations on one machine. They are
not a guarantee for another machine, another build or another input shape.

## Machine

| field | value |
|---|---|
| CPU model | Intel Core Processor (Haswell, no TSX, IBRS) |
| cores | 4 |
| memory | 12,255,084 KiB |
| operating system | Linux |

## Toolchain

| field | value |
|---|---|
| OCaml | 5.3.0 |
| dune | 3.17.2 |
| build profile | release |

## Fixture

The fixture is one trace with a single declared variable named `v`. The value
of `v` is a JSON array of 1,000,000 `{"#bigint":"0"}` objects. The trace holds
2,000,008 nodes by the reader's node count: the root object, the `vars` array,
one variable name, the `states` array, the state object, the state `#meta`
object, the `index` number, the value array, and 1,000,000 elements at two
nodes each (the `{"#bigint":"0"}` object and its member value).

## Command

```sh
dune exec --profile release bench/bench_decode.exe -- 1000000 5
```

The first argument is the number of value elements. The second is the run count
per configuration. The benchmark runs each configuration five times and reports
the shortest processor time. The timer is `Sys.time`, so the figures are
processor time, not wall time.

## Results

| measurement | value |
|---|---|
| plain read, best of 5 | 1.428659 s |
| plain decode cost per node | 714.33 ns |
| read with a `Continue` callback, best of 5 | 1.933159 s |
| budget read cost per node | 966.58 ns |
| callback cost per node | 252.25 ns |

The callback figure is the difference between the two reads divided by the node
count. It includes the visit record and the JSON path built for each
consultation, not only the callback call. The callback is consulted once per
visited node.

## Notes

The cost covers the parse stage and the value-decode stage. The budget read
consults the callback once per node before the node's children are visited.

The figures come from one machine and one build. A different compiler version,
a different dune profile or a different input shape can produce different
numbers. Re-run the command above to measure the machine you use.
