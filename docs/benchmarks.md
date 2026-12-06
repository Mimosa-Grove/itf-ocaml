# Benchmarks

These figures record the decode cost per node and the budget-callback cost per
node. The method measures wall time, discards one cold run and reports the best
of five measured runs with the measured band. The fixture carries the eleven ITF
forms.

The figures are observations on one machine. They are not a guarantee for
another machine, another build or another input shape. The numbers do not
compare this library with another implementation.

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
| dune | 3.25.0 |
| build profile | release |
| timer | `Unix.gettimeofday` |

## Fixture

The fixture is one trace with a single declared variable named `v`. The value of
`v` is a list of 50,000 clusters. Each cluster carries the eleven ITF forms in
one list. The forms are a bool, a string, a `#bigint`, a list, a `#tup`, a `#set`
and a `#map`. The remaining forms are a record, a variant, a unit and an
`#unserializable`. The trace holds 1,450,008 nodes by the reader's node count.

## Command

```sh
dune exec --profile release bench/bench_decode.exe -- 50000 5
```

The first argument is the cluster count. The second is the measured run count
per configuration.

## Methodology

The timer is `Unix.gettimeofday`, so the figures are wall time, not processor
time. Each configuration runs once cold and then five measured runs. The cold
run stays in the output and does not enter the reported figure. The reported
figure is the best of the five measured runs. The band states the lowest and
the highest measured run. The spread states the difference between them.

## Results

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
consultation. The callback is consulted once per visited node.

## Notes

The cost covers the parse stage and the value-decode stage. The budget read
consults the callback once per node before the node's children are visited.

The cold run is slower than the measured runs in both configurations, so the
discard changes the reported figure. The measured spread appears with the
band, so a reader can compare a later run against it.

The figures come from one machine and one build. A different compiler version,
a different dune profile or a different input shape can produce different
numbers. Re-run the command above to measure the machine you use.
