#!/usr/bin/env bash
# run_tests.sh - build the project and run every acceptance cell.
# Licence: AGPL-3.0-or-later; see README.md.
set -u

DIR="$(cd "$(dirname "$0")" && pwd)"
DUNE=(dune)
if ! command -v dune >/dev/null 2>&1 && command -v opam >/dev/null 2>&1; then
  DUNE=(opam exec -- dune)
fi

if ! command -v "${DUNE[0]}" >/dev/null 2>&1; then
  echo "FAIL dune: not on PATH"
  echo "RESULT: fail"
  exit 1
fi

cd "$DIR" || exit 1
if "${DUNE[@]}" build; then
  echo "PASS dune build"
else
  echo "FAIL dune build"
  echo "RESULT: fail"
  exit 1
fi

if "${DUNE[@]}" exec test/test_json.exe; then
  echo "PASS acceptance cells: json"
else
  echo "FAIL acceptance cells: json"
  echo "RESULT: fail"
  exit 1
fi

if "${DUNE[@]}" exec test/test_value.exe; then
  echo "PASS acceptance cells: value"
else
  echo "FAIL acceptance cells: value"
  echo "RESULT: fail"
  exit 1
fi

if "${DUNE[@]}" exec test/test_reader.exe; then
  echo "PASS acceptance cells: reader"
else
  echo "FAIL acceptance cells: reader"
  echo "RESULT: fail"
  exit 1
fi

if "${DUNE[@]}" exec test/test_budget.exe; then
  echo "PASS acceptance cells: budget"
else
  echo "FAIL acceptance cells: budget"
  echo "RESULT: fail"
  exit 1
fi

if "${DUNE[@]}" exec test/test_writer.exe; then
  echo "PASS acceptance cells: writer"
else
  echo "FAIL acceptance cells: writer"
  echo "RESULT: fail"
  exit 1
fi

if "${DUNE[@]}" exec bench/bench_decode.exe -- --self-check; then
  echo "PASS bench methodology: cold run visible and excluded"
else
  echo "FAIL bench methodology: cold run visible and excluded"
  echo "RESULT: fail"
  exit 1
fi

# The corpus binding runs when a corpus checkout is named. The marker and the
# counts lines are the proof; a skip is not a pass.
if [ -n "${ITF_CORPUS_ROOT:-}" ]; then
  if "${DUNE[@]}" exec test/test_corpus.exe -- "$ITF_CORPUS_ROOT"; then
    echo "PASS corpus binding"
  else
    echo "FAIL corpus binding"
    echo "RESULT: fail"
    exit 1
  fi
else
  echo "SKIP corpus binding: ITF_CORPUS_ROOT unset"
fi

echo "RESULT: pass"
