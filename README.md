# c_of_ocaml: OCaml plugins to wasm, without a C compiler

> **Experimental branch (`exp-linear-wasm`).** The `exp-` prefix marks an
> experiment. It is not actively maintained: it is not merged into `master`,
> not released, not rebased on new versions, and may stop building at any
> time. Unlike c_of_ocaml, its code was mostly written by an AI coding agent
> ("vibe-coded"). c_of_ocaml itself (OCaml bytecode to C, for WebAssembly) is
> developed on `master`: see its
> [README](https://github.com/rboudrouss/C_of_ocaml/blob/master/README.md).

This branch adds a backend to c_of_ocaml that compiles OCaml bytecode
(plugins, `.cmo` and `.cma`, or whole programs) directly to WebAssembly
modules: no C, no emscripten, no linker.

```sh
c_of_ocaml plugin.cma -o plugin.wasm
c_of_ocaml program.bc -o program.wasm
```

The module is an emscripten side module with the ABI of the plugins of
[ocaml-emcc](https://github.com/rboudrouss/ocaml-emcc). A program built by
ocaml-emcc that loads plugins (`Emcc_dynlink`) loads it as it is, in node or
in a web page.

Since this step needs no native tool, and c_of_ocaml is itself an OCaml
program that runs in wasm, the step from bytecode to a loaded plugin can
happen in a browser: `compiler/lwasm-playground` compiles OCaml source in a
page and runs it (see [below](#compiling-ocaml-in-a-web-page)).

|  | `ocaml-emcc plugin` (master) | `c_of_ocaml -o x.wasm` (this branch) |
| --- | --- | --- |
| Pipeline | bytecode → C → emcc `-O2` → side module | bytecode → side module |
| Needs | c_of_ocaml, emsdk (clang, wasm-ld) | c_of_ocaml only |
| Runs in a browser | no | yes (c_of_ocaml compiled to wasm) |
| Compile time (small plugin) | about 0.7 s | a few milliseconds |
| Size (small plugin) | about 20 KB | 3 to 4 times smaller |
| Speed | reference | 1.16 to 1.3 times slower (geometric means), plus 90 ms of startup |
| Effects, `--cps-stack`, JSPI | yes | yes |
| Backtraces, own C stubs | yes | no |

## Requirements

- OCaml 5 (tested with 5.5), the switch of the program and of its plugins.
- To build the host program:
  [ocaml-emcc](https://github.com/rboudrouss/ocaml-emcc) with emsdk, in
  compiled mode (the default), with wasm tail calls (the default, not
  `--no-tail-calls`), and without `--threads`.
- Plugins need no tool other than c_of_ocaml.

## Building

The backend is part of the `c_of_ocaml` command of this branch:

```sh
git clone -b exp-linear-wasm https://github.com/rboudrouss/C_of_ocaml.git
cd C_of_ocaml
opam install -y --deps-only ./c_of_ocaml.opam
dune build --profile release compiler/bin-c_of_ocaml/c_of_ocaml.exe
export C_OF_OCAML=$PWD/_build/default/compiler/bin-c_of_ocaml/c_of_ocaml.exe
```

To build the host with the same c_of_ocaml, set
`OCAML_EMCC_C_OF_OCAML=$C_OF_OCAML` for ocaml-emcc.

## Usage

### 1. The host program

The host is an ordinary ocaml-emcc program that uses `ocaml-emcc.dynlink`,
linked with `-linkall` so that the plugins can use any of its modules
(those of the standard library included):

```ocaml
(* host.ml *)
let () =
  match Emcc_dynlink.loadfile Sys.argv.(1) with
  | () -> ()
  | exception e -> prerr_endline (Printexc.to_string e)
```

```sh
ocamlfind ocamlc -package str,ocaml-emcc.dynlink -linkpkg -linkall host.ml -o host.bc
ocaml-emcc link host.bc -o host.js --node-fs    # --dynlink is implied by Emcc_dynlink
```

With dune, `(libraries ocaml-emcc.dynlink)`, `(link_flags (-linkall))` and
`ocaml-emcc build host.js` do the same.

### 2. The plugin

A plugin is a `.cmo` or a `.cma`, compiled against the same interfaces as
the host:

```sh
ocamlfind ocamlc -package str -c plugin.ml
c_of_ocaml plugin.cmo -o plugin.wasm
node host.js plugin.wasm
```

When it is loaded, the plugin checks that the units it uses are loaded, that
it does not define one already loaded, and that the interfaces it was
compiled against are those of the loaded units (CRCs). It then runs the
initialization of its modules. A plugin can use the modules of the plugins
loaded before it. The C primitives it calls must be in the host, which
exports the runtime, its stubs and those of its libraries.

### 3. In a web page

The same `host.js` and `host.wasm` run in a page (see "In a browser" in the
README of ocaml-emcc). Plugins are fetched with `Emcc_dynlink.load_url`:

```ocaml
let () =
  Emcc_dynlink.load_url "plugin.wasm" (function
    | Ok () -> print_endline "loaded"
    | Error e -> prerr_endline (Printexc.to_string e))
```

### Options of the host

A plugin is compiled with the options of its host that change the code:

| host (`ocaml-emcc link`) | plugin (`c_of_ocaml`) |
| --- | --- |
| (none) | (none) |
| `--effects double-translation` | `--effects double-translation` |
| `--cps-stack` | `--cps-stack` |
| `--jspi` | (none: the code for new segments is always there) |

`--effects double-translation` and `--cps-stack` give the functions which
may perform an effect, or recurse, a second version in continuation-passing
style, as in the C backend (see "Effect handlers" and "CPS stack" in the
[README of master](https://github.com/rboudrouss/C_of_ocaml/blob/master/README.md)).
The loader refuses a plugin whose double translation differs from that of
its host. JSPI and `--cps-stack` let recursions go deeper than the stack of
the wasm engine: on new segments of it, or in CPS on the heap.

### Whole programs

A linked bytecode program can be compiled too:

```sh
ocamlfind ocamlc -package str -linkpkg prog.ml -o prog.bc
c_of_ocaml prog.bc -o prog.wasm
```

The whole program, its own copy of the standard library included, becomes a
side module that registers no unit. A small ocaml-emcc host provides the
runtime and the C stubs, and loads it. The program's `Domain` module
reinitializes the domain-local state, so the host saves and restores it.
An uncaught exception ends the program as natively (its `at_exit`, the
message, exit code 2), through the program's `Printexc`. When the program
does not link `Printexc`, the host's handler below prints the message
instead, and the program's own `at_exit` functions do not run:

```ocaml
(* runner.ml *)
external dls_get : unit -> Obj.t = "%dls_get"
external dls_set : Obj.t -> unit = "caml_domain_dls_set"

let () =
  let dls = dls_get () in
  Callback.register "Printexc.handle_uncaught_exception" (fun exn (_ : bool) ->
      dls_set dls;
      flush_all ();
      prerr_endline ("Fatal error: exception " ^ Printexc.to_string exn);
      exit 2);
  dls_set (Obj.repr [||]);
  Emcc_dynlink.loadfile (Sys.getenv "LWASM_PROGRAM");
  dls_set dls
```

```sh
ocamlfind ocamlc -package ocaml-emcc.dynlink -linkpkg -linkall runner.ml -o runner.bc
ocaml-emcc link runner.bc -o runner.js --node-fs
LWASM_PROGRAM=prog.wasm node runner.js
```

The runner must also link the C stubs the program uses (the packages of its
stub libraries, or `-l libfoo.a` for those of the project).
`benchmarks/lwasm/bench.py` builds such runners for the benchmarks.

### Compiling OCaml in a web page

`compiler/lwasm-playground` is a page that compiles OCaml source and runs it,
all in the browser. Its program, built by ocaml-emcc, contains the bytecode
compiler (compiler-libs) and this backend. For each snippet, it:

1. writes the source to emscripten's file system,
2. compiles it to a `.cmo` with `Compile.implementation` (as `ocamlc -c`),
   against the `.cmi` of the standard library, preloaded in `/stdlib`,
3. compiles the `.cmo` to a side module with `Lw_compile.file`,
4. loads it in the program itself with `Emcc_dynlink.loadfile`.

Snippet *n* is the unit `Snippet`*n*: it can use the earlier ones. The page
calls `lwasmPlayground.run(source)`, which returns the log (errors, warnings)
and the time of each step.

```sh
dune build compiler/lwasm-playground/playground.bc   # with ocaml-emcc.dynlink in OCAMLPATH
mkdir -p www/stdlib && cd www
cp $(ocamlfind ocamlc -where)/{stdlib,stdlib__*,camlinternal*,std_exit}.cmi stdlib/
cp ../_build/default/compiler/lwasm-playground/{playground.bc,index.html} .
ocaml-emcc link playground.bc -o playground.js -- --preload-file stdlib@/stdlib -sALLOW_MEMORY_GROWTH=1
python3 -m http.server     # then open http://localhost:8000/
```

The program is linked in compiled mode (the plugins need it), in about three
minutes on 4 cores: 17 MB of wasm, 230 KB of `.cmi`. In Chromium, a small
snippet compiles in about 10 ms with `ocamlc` and 3 ms with c_of_ocaml, and
loads in 2 ms (the first one takes longer, while the engine compiles the
compiler). `compiler/lwasm-playground/test.js` does the same under node.

## Status

`tools/lwasm_tests.sh` runs the tests of `compiler/tests-ocaml` and
`compiler/tests-c` as plugins of a host that it builds with ocaml-emcc (see
its header for its variables, `HOST_FLAGS` and `COOC_FLAGS` for the options
of the host and of the plugins). With OCaml 5.5, of the 248 tests that
ocamlc compiles:

| host and plugins | pass |
| --- | ---: |
| no option | 194 |
| `--jspi` (host) | 198 |
| `--effects double-translation` | 225 |
| `--cps-stack` | 229 |
| `--effects double-translation`, `--jspi` (host) | 229 |

Without double translation, the tests of effect handlers fail, and without
JSPI or `--cps-stack` some deep recursions. The 19 tests failing in all
modes start domains, need arguments, files or C stubs, are known failures of
the C backend, or fail the same way with the plugins built by `ocaml-emcc
plugin` (marshaled closures, memprof); two print an uncaught exception
through the host rather than as OCaml does. The four plugins of
ocaml-emcc's `tests/dynlink`, compiled by this backend, give its expected
output.

## Performance

`benchmarks/lwasm/bench.py` compares three builds of 113 programs (39
micro-benchmarks, 62 of Sandmark, 12 runs of 8 applications: alt-ergo,
camlboy, cpdf, js_of_ocaml, menhir, ocamlc, ocamlformat, odoc): ocamlopt with
flambda `-O3`, `ocaml-emcc link` (C, emcc `-O2`) and this backend, under
node 26 on a Ryzen 7 1700X. Geometric means of the ratios of wall times:

| group | emcc / flambda | lwasm / flambda | lwasm / emcc |
| --- | ---: | ---: | ---: |
| micro | 1.12 | 1.47 | 1.31 (1.16 for the runs over 0.5 s) |
| Sandmark | 1.04 | 1.32 | 1.27 (1.16) |
| applications | 2.48 | 3.13 | 1.26 |

- Startup: 150 ms for an empty program, against 61 ms with ocaml-emcc and
  1 ms natively. Most of it is emscripten's JavaScript loading the host as
  a main module (its exports, the GOT), a fixed cost of plugins. The
  applications run once per input file (odoc, alt-ergo, ocamlc) pay it
  each time, along with the compilation of a module of several MB.
- Same speed as emcc or faster on floating point code and on arrays of
  unknown kind (qr_decomposition 0.67, levinson_durbin 0.94, mandelbrot6
  0.90). Slowest on short calls and closures (tak, nqueens, objects: 1.5 to
  1.8), where V8 keeps fewer values in registers than LLVM, and on calls to
  the runtime of the host (string_split 1.7, compare_lists 1.6), slower
  across modules.
- Not comparable: some Sandmark programs need 63-bit integers or arrays
  larger than wasm32 allows (fft, json, knucleotide, mergesort,
  sequence_cps, menhir's sysver grammar...), and LLVM deletes the work of
  some micro-benchmarks (loop, alloc, array_fold).

```sh
cd benchmarks/lwasm
python3 bench.py fetch && python3 bench.py build && python3 bench.py run --runs 3
python3 bench.py report results/*.jsonl
```

## Limitations

- OCaml 5, wasm32. Hosts with wasm tail calls, without threads.
- No backtraces: the debug information is ignored.
- A plugin cannot bring C stubs of its own.

## How it works

The backend reuses everything of the C backend up to the generation of C
text (the optimizer of js_of_ocaml, then the analyses of `compiler/lib-c`),
and emits wasm instead. See
[compiler/lib-lwasm/README.md](compiler/lib-lwasm/README.md).

c_of_ocaml is a fork of [js_of_ocaml](https://github.com/ocsigen/js_of_ocaml).
