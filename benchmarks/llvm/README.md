# Benchmarks of llvm_of_ocaml

Compares the executables produced by `llvm_of_ocaml` with those of
`ocamlopt`, with flambda (`-O3`, the reference) and without it.

## Programs

- `micro`: small programs, those of `../sources/ml` and those of `micro/`
  (allocation, closures, exceptions, effects, floats, bigarrays, objects...).
- `sandmark`: the sequential benchmarks of
  [Sandmark](https://github.com/ocaml-bench/sandmark) (benchmarks game,
  numerical analysis, stdlib, GC stress tests, Lwt, zarith...), at a fixed
  commit.
- `parallel`: Sandmark benchmarks run with 4 domains.
- `app`: real programs and workloads: ocamlc and ocamlopt (compiling a
  14000-line file), menhir (three grammars), alt-ergo (two proofs), cpdf
  (two PDF operations), ocamlformat (60 files), odoc (the documentation of
  the standard library), js_of_ocaml (compiling ocamlc), CAMLBOY (an
  emulator), llvm_of_ocaml itself.

The third-party programs are built with dune from their opam sources;
`(modes byte exe)` is added to their executables so that one build gives
the native executable and the bytecode that `llvm_of_ocaml` compiles. The
native executables of the flambda switch are compiled with
`OCAMLPARAM=_,O3=1` (the installed libraries too, see Setup).

## Measurements

`pmcrun` runs a program pinned to a core (four cores for `parallel`) and
records its wall time, user and system times, maximum resident size and, with
`perf_event_open`, the user-space instructions, cycles, branch misses and L1
data cache misses of the process and its children. The runs are interleaved:
each round runs the benchmarks in a random order and, for each one, the
variants in a random order. The output (standard output and the files a
program writes) of each variant is compared with that of flambda.

The report gives, per benchmark, the median of each variant, the ratio to
flambda with a 95% bootstrap interval, the ratios of instructions, cycles and
memory, then the geometric means per group. A ratio below 1 is faster than
flambda.

## Setup

Two opam switches with OCaml 5.5.2: `llvm-flambda`
(`ocaml-variants.5.5.2+options ocaml-option-flambda`) and `llvm-vanilla`
(`ocaml-base-compiler.5.5.2`), with the dependencies of the programs:

```
export OCAMLPARAM=_,O3=1   # flambda switch only
opam install --deps-only alt-ergo.2.4.3 cpdf ocamlformat odoc js_of_ocaml-compiler
opam install lwt sexplib re camlpdf zarith yojson menhirLib domainslib uuidm \
  ocplib-endian react camlp-streams num checkseum bigstringaf
```

Then, `BENCH_ROOT` being the work directory (default `~/llvm-work/bench2`):

```
./bench.py fetch          # sources of Sandmark and of the programs
./bench.py build          # also builds llvm_of_ocaml from this repository
./bench.py run --runs 5   # results/DATE.jsonl
./bench.py report results/DATE.jsonl --html report.html
```

`--only` and `--skip` select benchmarks by name, group or project;
`--variants` selects among `flambda`, `vanilla`, `llvm` and `llvm-o3`
(`llvm_of_ocaml --opt 3`), and `report --llvm` which one the report
compares. `BENCH_CPU` (default 2) and `BENCH_CPUS4` (default 4-7) choose
the cores. Measure on an idle machine: the harness warns when the load
average is above 1.

`Sys.opaque_identity` disappears in the bytecode, so a benchmark whose
work is only kept alive by it is not comparable; such benchmarks are
marked in `suite.py` and left out of the means.
