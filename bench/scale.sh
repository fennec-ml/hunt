#!/usr/bin/env bash
# What hunt costs a project of many libraries: LIBS libraries x MODS modules x TESTS inline tests, all depending on the first.
#   bench/scale.sh [libs] [mods] [tests]      (default 24 4 50 = 4,800 tests, about a minute)
set -euo pipefail
LIBS=${1:-24} MODS=${2:-4} TESTS=${3:-50}
. "$(dirname "$0")/common.sh"

library() { # folder, stanza
  mkdir -p "$1"
  local n=${1##*/l} uses=''
  [ "$n" = 1 ] || uses='(libraries l1)'
  echo "(library (name l$n) $uses $2 (preprocess (pps hunt.ppx)))" > "$1/dune"
  for m in $(seq "$MODS"); do
    { echo 'let f x = List.init x (fun i -> i * x)'
      [ "$n" = 1 ] || echo 'let _ = L1.M1.f'
      for t in $(seq "$TESTS"); do echo "let%test \"case $t of module $m\" = List.length (f $t) = $t"; done
    } > "$1/m$m.ml"
  done
}

project() { # name, stanza of each library, modes of the one runner
  mkdir "$1"; echo '(lang dune 3.17)' > "$1/dune-project"
  for l in $(seq "$LIBS"); do library "$1/l$l" "$2"; done
  [ -n "$2" ] && return
  mkdir "$1/all"
  echo "(test (name main) $3 (link_flags (-linkall)) (libraries hunt.unit $(seq -f 'l%g' "$LIBS" | tr '\n' ' ')))" > "$1/all/dune"
  echo 'let () = Hunt_unit.main ~libraries:true ()' > "$1/all/main.ml"
}

measure() { # name
  cd "$1"
  local cold leaf core
  cold=$(seconds dune test)
  echo 'let%test "one more" = f 2 = [ 0; 2 ]' >> l2/m1.ml; leaf=$(seconds dune test)
  echo 'let more = 1' >> l1/m1.ml; core=$(seconds dune test)
  printf '%-24s %9s s %9s s %9s s\n' "$1" "$cold" "$leaf" "$core"
  cd ..
}

project each '(inline_tests)' ''
project one '' ''
project one-bytecode '' '(modes byte)'
echo "$LIBS libraries, $((LIBS * MODS * TESTS)) tests"
printf '%-24s %11s %11s %11s\n' runner everything 'edit a leaf' 'edit l1'
for p in each one one-bytecode; do measure "$p"; done
