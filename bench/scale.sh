#!/usr/bin/env bash
# What hunt costs a large project: LIBS libraries x MODS modules x TESTS inline tests.
#   bench/scale.sh [libs] [mods] [tests]      (default 60 4 50 = 12,000 tests)
# Prints: cold build with and without tests, one-file edit to verdict, and the runner's own time.
set -euo pipefail
LIBS=${1:-60} MODS=${2:-4} TESTS=${3:-50}
root=$(cd "$(dirname "$0")/.." && pwd)
(cd "$root" && dune build @install)
export OCAMLPATH="$root/_build/install/default/lib${OCAMLPATH:+:$OCAMLPATH}" DUNE_CACHE=disabled
w=$(mktemp -d "${TMPDIR:-/tmp}/hunt-scale.XXXXXX"); trap 'rm -rf "$w"' EXIT; cd "$w"
echo '(lang dune 3.17)' > dune-project
backend='(inline_tests)'
[ -n "${HUNT_BENCH_OLD:-}" ] && backend='(inline_tests (backend hunt.runner))'
for l in $(seq "$LIBS"); do
  mkdir "l$l"
  echo "(library (name l$l) $backend (preprocess (pps hunt.ppx)))" > "l$l/dune"
  for m in $(seq "$MODS"); do
    { echo 'let f x = List.init x (fun i -> i * x)'
      for t in $(seq "$TESTS"); do echo "let%test \"case $t of module $m\" = List.length (f $t) = $t"; done
    } > "l$l/m$m.ml"
  done
done
now() { perl -MTime::HiRes=time -e 'printf "%.3f", time'; }
timed() { local a; a=$(now); "${@:2}" >out.log 2>&1 || { cat out.log; exit 1; }; perl -e "printf \"%-34s %6.2f s\n\", '$1', $(now) - $a"; }
echo "$LIBS libraries, $((LIBS * MODS * TESTS)) tests"
timed "cold build, no tests linked" dune build @check
timed "then: link and run every test" dune test
echo 'let%test "one more" = f 2 = [ 0; 2 ]' >> l1/m1.ml
timed "edit one file, to its verdict" dune test
r=$(find _build/default/l1 -name '*.exe' | head -1)
if [ -n "$r" ]; then
  (cd _build/default/l1 && perl -MTime::HiRes=time -e '$a=time; system("$ARGV[0] >/dev/null") for 1..20; printf "%-34s %6.1f ms\n", "one runner process, '$((MODS*TESTS))' tests", (time-$a)*50' "$w/$r")
fi
