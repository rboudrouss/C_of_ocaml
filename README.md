# llvm_of_ocaml

> **Experimental branch (`exp-llvm`).** The `exp-` prefix marks an
> experiment. It is not actively maintained: it is not merged into `master`,
> not released, not rebased on new versions, and may stop building at any
> time. Unlike c_of_ocaml, its code was mostly written by an AI coding agent
> ("vibe-coded"). c_of_ocaml itself (OCaml bytecode to C, for WebAssembly) is
> developed on `master`: see its
> [README](https://github.com/rboudrouss/C_of_ocaml/blob/master/README.md).

llvm_of_ocaml compiles an OCaml bytecode executable (`.bc`) to a native
executable through LLVM. It explores how fast compiled OCaml bytecode can
get, compared with `ocamlopt` and flambda.

```sh
ocamlfind ocamlc -package unix -linkpkg prog.ml -o prog.bc
llvm_of_ocaml prog.bc -o prog
./prog
```

The bytecode goes through the optimizer of js_of_ocaml and the analyses of
c_of_ocaml (closure conversion, unboxed numbers), then becomes LLVM IR,
compiled by `opt` and `llc`. The executable is linked with the bytecode
runtime of the switch (`libcamlrun.a`) without its interpreter. The garbage
collector finds the values on the native stack through LLVM's statepoints
(stack maps). Effect handlers run on native stacks of their own, as with
`ocamlopt`. The C stubs of the libraries are the static libraries of their
bytecode stubs.

## Requirements

- OCaml 5 (tested with 5.3 to 5.5). OCaml 4.14 is not supported.
- LLVM 19 or later: `opt`, `llc`, `llvm-split`, `objcopy` and `clang` in
  `PATH`.
- The `ocamlc` of the switch which compiled the bytecode, in `PATH`:
  llvm_of_ocaml takes the runtime (`libcamlrun.a`, `caml/`) and the stub
  libraries from it.
- x86-64, AArch64 or i686, on Linux (see [Targets](#targets)).

## Building

llvm_of_ocaml is not packaged. Build it from this branch:

```sh
git clone -b exp-llvm https://github.com/rboudrouss/C_of_ocaml.git
cd C_of_ocaml
opam install -y --deps-only ./c_of_ocaml.opam
dune build --profile release compiler/bin-llvm_of_ocaml/llvm_of_ocaml.exe
ln -s $PWD/_build/default/compiler/bin-llvm_of_ocaml/llvm_of_ocaml.exe ~/.local/bin/llvm_of_ocaml
```

## Usage

Any bytecode executable works as input: `ocamlc`, ocamlfind or dune. Its
compilation units are compiled together, as a whole program. With `ocamlc
-g`, the exceptions have the backtraces of the bytecode.

```sh
ocamlfind ocamlc -g -package str,unix -linkpkg a.ml b.ml -o prog.bc
llvm_of_ocaml prog.bc -o prog
```

With dune, ask for the bytecode of the executable, then compile it:

```
(executable
 (name main)
 (modes byte exe))
```

```sh
dune build ./main.bc
llvm_of_ocaml _build/default/main.bc -o main
```

The stubs of the libraries are found from the bytecode (in
`CAML_LD_LIBRARY_PATH`, `ld.conf` and the directories of the packages). Give
their system libraries with `-cclib`, for instance `-cclib -lgmp` for zarith.

### Options

| Option | Effect |
| --- | --- |
| `-o FILE` | The executable, or the LLVM IR if `FILE` ends with `.ll`. |
| `-O N` | Optimization level of LLVM (default 3). |
| `--opt {1,2,3}` | Optimization profile of js_of_ocaml's intermediate code (default 1). |
| `-j N` | Compile `N` parts of a large program in parallel (`llvm-split`, then `llc` on each part). |
| `-cclib OPT`, `-ccopt OPT` | Options of the linker and of the C compiler. |
| `--cc CC`, `--opt-tool OPT`, `--llc LLC` | The C compiler and linker, `opt` and `llc` to use. |
| `--runtime-object FILE` | The runtime support, already compiled (from `camll_runtime.c`), instead of compiling it for each program. |
| `--runtime-files DIR` | Write the runtime support (`camll_runtime.c`) to `DIR` and exit. |
| `--portable` | Find the frames with the unwind tables and switch fibers with `ucontext`, with no assumption on the architecture. |
| `--target TRIPLE`, `--sysroot DIR`, `--target-lib DIR` | Cross-compile (see [Targets](#targets)). |
| `--keep DIR` | Keep the intermediate files (`.ll`, objects) in `DIR`. |

`LLVM_OF_OCAML_VERBOSE=1` prints the commands it runs. The settings of the
runtime are those of OCaml (`OCAMLRUNPARAM`: `l` for the size of the stack,
`s` for the minor heap...).

## Targets

x86-64 and i686 are native targets: the runtime walks the stack with the
layout of the frames, and switches fibers in assembly code. AArch64 needs
`--portable` (implied by `--target aarch64-...`). LLVM has the statepoints
and guaranteed tail calls needed only on x86-64, i686, AArch64 and
LoongArch64.

To cross-compile, build the runtime of OCaml for the target (`./configure
--host=TRIPLE CC="clang --target=TRIPLE --sysroot=DIR"
--disable-native-compiler`, then `make runtime/libcamlrun.a`), and give its
directory (`caml/`, `libcamlrun.a`, the stub libraries, `Makefile.config`):

```sh
llvm_of_ocaml prog.bc -o prog --target aarch64-linux-gnu \
  --sysroot /path/to/aarch64-sysroot --target-lib /path/to/ocaml-aarch64-lib
```

## Status

- **Tests**: `tools/llvm_of_ocaml_tests.sh` runs `compiler/tests-ocaml`.
  240 of 246 pass on x86-64 and on AArch64 (qemu), and 244 of 246 on i686
  against a 32-bit `ocamlrun`. The others need arguments or test
  js_of_ocaml-specific behaviour. They also pass with a tiny minor heap
  (`OCAMLRUNPARAM=s=4k`).
- **Ecosystem**: js_of_ocaml, menhir, ocamlformat and odoc compiled by
  llvm_of_ocaml give the same outputs as their native builds; the test
  suites of lwt, eio, domainslib and containers pass.
- **Speed** (December 2026, on a Ryzen 7 1700X, 127 programs against
  `ocamlopt` with flambda `-O3`, see `benchmarks/llvm`): 14% faster in
  geometric mean (an emulator, camlboy, 7.5 s against 9.7 s; lexifi 5.7
  against 6.9 s; menhir 10% faster; llvm_of_ocaml compiled by itself 4%
  faster), 4 to 17% slower on call-heavy code (fib, taku), lazy lists,
  ephemerons (zdd) and js_of_ocaml, 1.3 times slower on fannkuch (the
  bytecode does not say that an array holds integers) and on Lwt thread
  rings (flambda inlines more), and 1.3 to 1.8 times slower on programs
  dominated by effect switches.
- **Compile time**: LLVM at `-O3` on a whole program is slow (about a
  minute and a half for `ocamlc.byte`); `-j` parallelizes the code
  generation.

## Limitations

- Whole programs only: no `Dynlink`, no toplevel, no separate compilation.
- OCaml 5 only, Linux only, on the targets above.
- Effects are slower than with `ocamlopt`, and slower again with
  `--portable` (AArch64).
- Large programs take long to compile.

## How it works

See [compiler/lib-llvm/README.md](compiler/lib-llvm/README.md): the
representation of the values, the garbage collection with statepoints, the
calling convention, the exceptions, the backtraces, the effect handlers and
the driver. The runtime support is `runtime/llvm/camll_runtime.c`.

llvm_of_ocaml is built on c_of_ocaml, itself a fork of
[js_of_ocaml](https://github.com/ocsigen/js_of_ocaml).
