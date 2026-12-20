#!/bin/bash
# Run tests with the wasm backend of c_of_ocaml (compiler/lib-lwasm).
#
#   tools/lwasm_tests.sh [TEST.ml...]
#
# Without arguments, runs the tests of compiler/tests-ocaml and
# compiler/tests-c. Each test is compiled by ocamlc to a .cma, by
# c_of_ocaml to a plugin (.wasm), loaded by a host program compiled by
# ocaml-emcc with --dynlink, run with node, and its output compared with its
# .expected file. Prints one line per test: PASS, FAIL or SKIP (ocamlc
# failed).
#
# Environment:
#   OCAML_EMCC  ocaml-emcc (default: ocaml-emcc), whose ocaml-emcc.dynlink
#               library ocamlfind finds
#   C_OF_OCAML  the compiler (default: the one built by dune in this tree)
#   HOST        the host program (default: built in WORKDIR)
#   JOBS        number of tests run in parallel (default: nproc)
#   WORKDIR     where the tests are built (default: a temporary directory)
#   NODE        node (default: node)
#   HOST_FLAGS  more flags for ocaml-emcc link when building the host
#               (--effects double-translation, --cps-stack, --jspi)
#   COOC_FLAGS  more flags for c_of_ocaml, matching those of the host
#               (--effects double-translation, --cps-stack)

set -u

ROOT=$(cd "$(dirname "$0")/.." && pwd)
C_OF_OCAML=${C_OF_OCAML:-$ROOT/_build/default/compiler/bin-c_of_ocaml/c_of_ocaml.exe}
OCAML_EMCC=${OCAML_EMCC:-ocaml-emcc}
JOBS=${JOBS:-$(nproc)}
NODE=${NODE:-node}
HOST_FLAGS=${HOST_FLAGS:-}
COOC_FLAGS=${COOC_FLAGS:-}
WORKDIR=${WORKDIR:-$(mktemp -d)}
mkdir -p "$WORKDIR"
WORKDIR=$(cd "$WORKDIR" && pwd)

if [ -z "${HOST:-}" ]; then
  mkdir -p "$WORKDIR/host"
  cat > "$WORKDIR/host/host.ml" <<'ML'
let () =
  match Emcc_dynlink.loadfile (Sys.getenv "LWASM_PLUGIN") with
  | () -> ()
  | exception e ->
      prerr_endline ("host: " ^ Printexc.to_string e);
      exit 2
ML
  (cd "$WORKDIR/host" \
    && ocamlfind ocamlc -package unix,str,ocaml-emcc.dynlink -linkpkg -linkall host.ml -o host.bc \
    && OCAML_EMCC_C_OF_OCAML=$C_OF_OCAML "$OCAML_EMCC" link host.bc -o host.js --node-fs $HOST_FLAGS) \
    > "$WORKDIR/host/build.log" 2>&1 \
    || { echo "cannot build the host, see $WORKDIR/host/build.log"; exit 2; }
  HOST=$WORKDIR/host/host.js
fi
export C_OF_OCAML HOST NODE WORKDIR COOC_FLAGS

run_test() {
  local ml=$1 dir name exp w deps files
  dir=$(cd "$(dirname "$ml")" && pwd)
  name=$(basename "$ml" .ml)
  exp=$dir/$name.expected
  w=$WORKDIR/$(basename "$dir")_$name
  rm -rf "$w"
  mkdir -p "$w"
  cp "$ml" "$w/"
  cd "$w" || return
  res() {
    echo "$1 $(basename "$dir")/$name $2"
  }
  deps=""
  for m in $(ocamlfind ocamldep -modules "$name.ml" | cut -d: -f2); do
    local f
    f=$(echo "${m:0:1}" | tr A-Z a-z)${m:1}
    if [ -f "$dir/$f.ml" ] && [ "$f" != "$name" ]; then
      cp "$dir/$f.ml" .
      [ -f "$dir/$f.mli" ] && cp "$dir/$f.mli" .
      deps="$deps $f.ml"
    fi
    if [ "$m" = Testing ]; then
      cp "$dir/../testing.ml" .
      deps="$deps testing.ml"
    fi
  done
  files=$(ocamlfind ocamldep -sort $deps "$name.ml")
  ocamlfind ocamlc -package unix,str -w -a -a $(ls ./*.mli 2>/dev/null) $files \
    -o "$name.cma" > build.log 2>&1 || { res SKIP ocamlc; return; }
  "$C_OF_OCAML" $COOC_FLAGS "$name.cma" -o "$name.wasm" > cooc.log 2>&1 \
    || { res FAIL "c_of_ocaml: $(head -c 150 cooc.log | tr '\n' ' ')"; return; }
  LWASM_PLUGIN=$name.wasm timeout 60 "$NODE" "$HOST" > out.txt 2>&1
  if diff -q <(sed -e '$a\' out.txt) <(sed -e '$a\' "$exp") > /dev/null; then
    res PASS ""
  else
    res FAIL "output: $(diff <(sed -e '$a\' out.txt) <(sed -e '$a\' "$exp") | head -3 | tr '\n' ' ' | head -c 150)"
  fi
}
export -f run_test

if [ $# -eq 0 ]; then
  set -- $(find "$ROOT/compiler/tests-ocaml" "$ROOT/compiler/tests-c" -name '*.ml' | sort \
    | while read -r f; do [ -f "${f%.ml}.expected" ] && echo "$f"; done)
fi
printf '%s\n' "$@" | xargs -P "$JOBS" -I{} bash -c 'run_test "$@"' _ {}
