#!/usr/bin/env bash
# What it costs to test a running program: FILES test files, each with its own instance of a small server.
#   bench/running.sh [files]      (default 24)
set -euo pipefail
FILES=${1:-24}
. "$(dirname "$0")/common.sh"

echo '(lang dune 3.17)' > dune-project
mkdir app; cp "$root/test/live/app/server.ml" app/; echo '(executable (name server) (libraries hunt))' > app/dune
kind() { # name, a test's body
  mkdir "$1"
  echo "(library (name $1) (libraries hunt) (inline_tests (deps ../app/server.exe)) (preprocess (pps hunt.ppx)))" > "$1/dune"
  echo 'let () = Hunt.app (Hunt.App.command (fun port -> [ "../app/server.exe"; string_of_int port ]))' > "$1/site.ml"
  for f in $(seq "$FILES"); do
    for t in 1 2 3 4 5 6; do echo "let%$1 \"$f.$t\" = fun $2"; done > "$1/t${f}_test.ml"
  done
}
kind http '() -> Hunt.Http.(get "/shop" ~expect:[ status 200 ]; get "/login" ~expect:[ status 200 ])'
kind browser 'page -> Hunt.Browser.(page |> goto "/shop" |> click "text=Add to cart" |> expect_text ".count" "1" |> fill "[name=name]" "ada" |> goto "/login" |> expect_visible "button" |> ignore)'
dune build @default ./http/.http.inline-tests/inline-test-runner.exe ./browser/.browser.inline-tests/inline-test-runner.exe

echo "$FILES files, $((FILES * 6)) tests of each kind"
for k in http browser; do
  runner="$w/_build/default/$k/.$k.inline-tests/inline-test-runner.exe"
  cd "$w/_build/default/$k"
  "$runner" --only-file t1_test >/dev/null # the first start of a new program is the system's time, not ours
  printf '%-10s %6s s   one file at a time %6s s\n' "$k" "$(seconds "$runner")" "$(seconds "$runner" --jobs 1)"
done
