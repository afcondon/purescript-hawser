#!/usr/bin/env bash
# check.sh: build Hawser with purerl, compile every Erlang file, and run
# Beam.Check on the BEAM. Prints what failed, or that nothing did.
set -euo pipefail
cd "$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
spago build >/dev/null 2>&1 || { spago build 2>&1 | tail -40; echo "purerl build failed"; exit 1; }
mkdir -p ebin
while IFS= read -r f; do
  beam="ebin/$(basename "${f%.erl}").beam"
  if [ ! -f "$beam" ] || [ "$f" -nt "$beam" ]; then
    # maybe_expr off because purerl's Data.Maybe defines `maybe`.
    erlc -disable-feature maybe_expr -W0 -o ebin "$f" || { echo "erlc failed: $f"; exit 1; }
  fi
done < <(find output-erl -name '*.erl')
erl -noshell -pa ebin -eval '
  case array:to_list(beam_check@ps:failures()) of
    [] -> io:format("hawser on the BEAM: 0 failures~n"), init:stop(0);
    Failed -> [io:format("FAIL  ~s~n", [F]) || F <- Failed], init:stop(1)
  end.'
