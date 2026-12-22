# For the scripts beside it: hunt as built here, an empty folder to work in, and a stopwatch.
root=$(cd "$(dirname "$0")/.." && pwd)
(cd "$root" && dune build @install)
export OCAMLPATH="$root/_build/install/default/lib${OCAMLPATH:+:$OCAMLPATH}" DUNE_CACHE=disabled
export CAML_LD_LIBRARY_PATH="$root/_build/install/default/lib/stublibs${CAML_LD_LIBRARY_PATH:+:$CAML_LD_LIBRARY_PATH}"
w=$(mktemp -d "${TMPDIR:-/tmp}/hunt-bench.XXXXXX"); trap 'rm -rf "$w"' EXIT; cd "$w"
now() { perl -MTime::HiRes=time -e 'printf "%.3f", time'; }
seconds() { local a; a=$(now); "$@" >"$w/out.log" 2>&1 || { cat "$w/out.log" >&2; exit 1; }; perl -e "printf '%.2f', $(now) - $a"; }
