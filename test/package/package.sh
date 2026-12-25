#!/bin/sh
# The first argument is hunt's META, as it will be installed.
set -eu
OCAMLPATH=$(cd "$(dirname "$1")/.." && pwd)${OCAMLPATH:+:$OCAMLPATH}
export OCAMLPATH
unset INSIDE_DUNE DUNE_BUILD_DIR HUNT_RUNNING 2>/dev/null || true
cd shop

# as opam builds it
dune build -p shop --workspace release.workspace @install 2>&1
if grep -q hunt _build/default/META.shop _build/install/default/lib/shop/dune-package; then
  echo "whoever installs this package gets hunt:"
  grep hunt _build/default/META.shop _build/install/default/lib/shop/dune-package
  exit 1
fi
if grep -q "three plums" _build/default/src/shop.a; then echo "a test is in the library"; exit 1; fi

# and as opam tests it, which leaves what it has built alone
HUNT_VERBOSE=1 dune build -p shop --build-dir _test @runtest >tests 2>&1 || { cat tests; exit 1; }
for name in "three plums" "the order does not matter" "what the interface hides"; do
  grep -q "$name" tests || { echo "\"$name\" was not run:"; cat tests; exit 1; }
done
