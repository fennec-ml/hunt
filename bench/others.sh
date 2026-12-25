#!/usr/bin/env bash
# The same tests with hunt and with the tools people know: LIBS libraries x MODS modules x TESTS tests, all depending on the first.
#   bench/others.sh SWITCH [libs] [mods] [tests]      (default 24 4 50)
# SWITCH is an opam switch with the same compiler and `opam install ppx_inline_test ppx_expect alcotest`. For browser tests
# beside Playwright see others_browser.sh.
set -euo pipefail
SWITCH=$1 LIBS=${2:-24} MODS=${3:-4} TESTS=${4:-50}
. "$(dirname "$0")/common.sh"

theirs=$(opam var lib --switch="$SWITCH")

project() { # name, stanza of each library, a test: "%s" its number
  mkdir "$1"; echo '(lang dune 3.17)' > "$1/dune-project"
  for l in $(seq "$LIBS"); do
    mkdir "$1/l$l"
    local uses=''; [ "$l" = 1 ] || uses='(libraries l1)'
    echo "(library (name l$l) $uses $2)" > "$1/l$l/dune"
    for m in $(seq "$MODS"); do
      { echo 'let f x = List.init x (fun i -> i * x)'
        [ "$l" = 1 ] || echo 'let _ = L1.M1.f'
        [ -z "$3" ] || for t in $(seq "$TESTS"); do echo "${3//%s/$t}"; done
      } > "$1/l$l/m$m.ml"
    done
  done
}

project hunt '(inline_tests) (preprocess (pps hunt.ppx))' 'let%test "case %s" = List.length (f %s) = %s'
# one runner for all libraries, as the README has it
project hunt-one '(preprocess (pps hunt.ppx))' 'let%test "case %s" = List.length (f %s) = %s'
mkdir hunt-one/all; echo 'let () = Hunt_unit.main ~libraries:true ()' > hunt-one/all/main.ml
echo "(test (name main) (modes byte) (link_flags (-linkall)) (libraries hunt.unit $(seq -f 'l%g' "$LIBS" | tr '\n' ' ')))" > hunt-one/all/dune
project ppx_inline_test '(inline_tests) (preprocess (pps ppx_inline_test))' 'let%test "case %s" = List.length (f %s) = %s'
project ppx_expect '(inline_tests) (preprocess (pps ppx_expect))' 'let%expect_test "case %s" = print_int (List.length (f %s)); [%expect {| %s |}]'
# alcotest has no tests in the source file: a program for each library
project alcotest '' ''
for l in $(seq "$LIBS"); do
  mkdir "alcotest/l$l/test"; echo "(test (name t) (libraries l$l alcotest))" > "alcotest/l$l/test/dune"
  { for m in $(seq "$MODS"); do echo "let m$m = ["
      for t in $(seq "$TESTS"); do echo "  Alcotest.test_case \"case $t\" \`Quick (fun () -> Alcotest.(check int) \"length\" $t (List.length (L$l.M$m.f $t)));"; done
      echo ']'; done
    echo "let () = Alcotest.run \"l$l\" ["; for m in $(seq "$MODS"); do echo "  \"m$m\", m$m;"; done; echo ']'; } > "alcotest/l$l/test/t.ml"
done

measure() { # name, where its libraries are
  local cold leaf core run="dune test"; [[ "$1" = hunt* ]] || run="env OCAMLPATH=$theirs dune test"
  cd "$1"
  cold=$(seconds $run)
  echo 'let more = 1' >> l2/m1.ml; leaf=$(seconds $run)
  echo 'let more = 1' >> l1/m1.ml; core=$(seconds $run)
  printf '%-18s %9s s %9s s %9s s\n' "$1" "$cold" "$leaf" "$core"
  cd ..
}
echo "$LIBS libraries, $((LIBS * MODS * TESTS)) tests"
printf '%-18s %11s %11s %11s\n' '' everything 'edit a leaf' 'edit l1'
for p in hunt hunt-one ppx_inline_test ppx_expect alcotest; do measure "$p"; done
