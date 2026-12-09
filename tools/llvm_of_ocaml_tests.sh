#!/usr/bin/env bash
# Runs the tests of compiler/tests-ocaml (or the .ml files given) compiled to
# bytecode by ocamlc then to native code by llvm_of_ocaml, comparing their
# output with the expected one.
#
# Environment:
#   LLVM_OF_OCAML  the compiler (default: the one built by dune)
#   LLOO_FLAGS     options of llvm_of_ocaml
#   OCAMLC_FLAGS   options of ocamlc (default -g)
#   OCAMLRUNPARAM  passed to the programs (s=4k stresses the GC)
#   REF=bytecode   compare with the output of ocamlrun rather than the
#                  .expected files
#   OCAMLRUN       the ocamlrun of the reference (default: ocamlrun)
#   JOBS           parallel jobs (default: the number of processors)
#   RUNTIME_CFLAGS options of clang for the runtime (default: -DCAMLL_PORTABLE
#                  -fPIC with --portable or a --target other than x86 in
#                  LLOO_FLAGS)
#   TARGET_LIB     the library of OCaml for the target (see --target-lib)
#   RUN            a command running the programs (an emulator)
#   TIMEOUT        the time limit of a program, in seconds (default 60)
#   WORKDIR        where to build the tests (default: a temporary directory)
#
# opt, llc, clang and ocamlfind must be in PATH.

set -u

ROOT=$(cd "$(dirname "$0")/.." && pwd)
LLVM_OF_OCAML=${LLVM_OF_OCAML:-$ROOT/_build/default/compiler/bin-llvm_of_ocaml/llvm_of_ocaml.exe}
JOBS=${JOBS:-$(nproc)}
LLOO_FLAGS=${LLOO_FLAGS:-}
OCAMLC_FLAGS=${OCAMLC_FLAGS:--g}
LIBDIR=${TARGET_LIB:-$(ocamlfind ocamlc -where)}
case " $LLOO_FLAGS " in
  *" --portable "* | *" --target "[!xi]*) RUNTIME_CFLAGS=${RUNTIME_CFLAGS:--DCAMLL_PORTABLE -fPIC} ;;
esac
RUNTIME_CFLAGS=${RUNTIME_CFLAGS:-}
RUN=${RUN:-}
TIMEOUT=${TIMEOUT:-60}
export LLVM_OF_OCAML LLOO_FLAGS OCAMLC_FLAGS RUN TIMEOUT

run_test() {
  local ml=$1
  local dir name exp w deps files rc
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
  ocamlfind ocamlc -package unix${EXTRA_PACKAGES:+,$EXTRA_PACKAGES} -linkpkg -w -a $OCAMLC_FLAGS $(ls ./*.mli 2>/dev/null) $files \
    -o "$name.bc" > build.log 2>&1 || { res SKIP ocamlc; return; }
  if [ "${REF:-}" = bytecode ]; then
    exp=$w/ocamlrun.txt
    timeout 60 "${OCAMLRUN:-ocamlrun}" "./$name.bc" > "$exp" 2>&1
  fi
  timeout 600 "$LLVM_OF_OCAML" $LLOO_FLAGS --runtime-object "$WORKDIR/camll_runtime.o" \
    "$name.bc" -o "$name.exe" > lloo.log 2>&1 \
    || { res FAIL "llvm_of_ocaml: $(grep -v '^ ' lloo.log | head -c 200 | tr '\n' ' ')"; return; }
  timeout "$TIMEOUT" $RUN "./$name.exe" > out.txt 2>&1
  rc=$?
  if [ -f "$exp" ]; then
    if diff -q <(sed -e '$a\' out.txt) <(sed -e '$a\' "$exp") > /dev/null; then
      res PASS ""
    else
      res FAIL "rc=$rc $(diff out.txt "$exp" | head -3 | tr '\n' ' ' | head -c 150)"
    fi
  elif [ $rc = 0 ]; then
    res PASS "(no expected output)"
  else
    res FAIL "rc=$rc $(tail -2 out.txt | tr '\n' ' ' | head -c 150)"
  fi
}
export -f run_test

if [ -z "${WORKDIR:-}" ]; then
  WORKDIR=$(mktemp -d)
  trap 'rm -rf "$WORKDIR"' EXIT
  trap 'exit 1' INT TERM
fi
mkdir -p "$WORKDIR"
export WORKDIR
"$LLVM_OF_OCAML" --runtime-files "$WORKDIR" || exit 1
clang $RUNTIME_CFLAGS -O2 -fno-strict-aliasing -fwrapv -I"$LIBDIR" -c "$WORKDIR/camll_runtime.c" \
  -o "$WORKDIR/camll_runtime.o" || exit 1

if [ $# -gt 0 ]; then
  tests=("$@")
else
  mapfile -t tests < <(ls "$ROOT"/compiler/tests-ocaml/*/*.ml)
fi
printf '%s\n' "${tests[@]}" | xargs -P "$JOBS" -I{} bash -c 'run_test "$1"' _ {} \
  | tee "$WORKDIR/results.txt"
echo "PASS $(grep -c '^PASS' "$WORKDIR/results.txt") FAIL $(grep -c '^FAIL' "$WORKDIR/results.txt") SKIP $(grep -c '^SKIP' "$WORKDIR/results.txt")"
