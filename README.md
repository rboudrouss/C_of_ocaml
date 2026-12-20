# c_of_ocaml: OCaml plugins to wasm, without a C compiler

> **Experimental branch (`exp-linear-wasm`).** The `exp-` prefix marks an
> experiment. It is not actively maintained: it is not merged into `master`,
> not released, not rebased on new versions, and may stop building at any
> time. Unlike c_of_ocaml, its code was mostly written by an AI coding agent
> ("vibe-coded"). c_of_ocaml itself (OCaml bytecode to C, for WebAssembly) is
> developed on `master`: see its
> [README](https://github.com/rboudrouss/C_of_ocaml/blob/master/README.md).

This branch adds a backend to c_of_ocaml that compiles OCaml plugins (`.cmo`,
`.cma`) directly to WebAssembly modules: no C, no emscripten, no linker.

```sh
c_of_ocaml plugin.cma -o plugin.wasm
```

The module is an emscripten side module with the ABI of the plugins of
[ocaml-emcc](https://github.com/rboudrouss/ocaml-emcc). A program built by
ocaml-emcc that loads plugins (`Emcc_dynlink`) loads it as it is, in node or
in a web page.

Since this step needs no native tool, and c_of_ocaml is itself an OCaml
program that runs in wasm, the step from bytecode to a loaded plugin can
happen in a browser. This could load arbitrary `.cma` files as plugins, or
compile and run OCaml written in a page.

|  | `ocaml-emcc plugin` (master) | `c_of_ocaml -o x.wasm` (this branch) |
| --- | --- | --- |
| Pipeline | bytecode → C → emcc `-O2` → side module | bytecode → side module |
| Needs | c_of_ocaml, emsdk (clang, wasm-ld) | c_of_ocaml only |
| Runs in a browser | no | yes (c_of_ocaml compiled to wasm) |
| Compile time (small plugin) | about 0.7 s | a few milliseconds |
| Size (small plugin) | about 20 KB | 3 to 4 times smaller |
| Speed | reference | about the same |
| Effects, `--cps-stack`, backtraces, own C stubs | yes | no |

## Requirements

- OCaml 5 (tested with 5.5), the switch of the program and of its plugins.
- To build the host program:
  [ocaml-emcc](https://github.com/rboudrouss/ocaml-emcc) with emsdk, in
  compiled mode (the default), with wasm tail calls (the default, not
  `--no-tail-calls`), without `--threads` and without effect handlers.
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

### Running the compiler in wasm

c_of_ocaml can be compiled by ocaml-emcc like any OCaml program. In
interpreted mode, this takes a few seconds:

```sh
dune build compiler/bin-c_of_ocaml/c_of_ocaml.bc
cp _build/default/compiler/bin-c_of_ocaml/c_of_ocaml.bc cooc.bc
chmod u+w cooc.bc
ocaml-emcc link --interpreted cooc.bc -o cooc.js --node-fs
node cooc.js plugin.cmo -o plugin.wasm
```

Under node, `cooc.js` gives the same `.wasm` byte for byte as the native
c_of_ocaml. In a page, the `.cmo` has to be put in emscripten's file system,
and the `.wasm` read from it. This has not been tried yet, nor compiling the
OCaml source itself in the page (with `ocamlc.byte`, compiled the same way).

## Status

`tools/lwasm_tests.sh` runs the tests of `compiler/tests-ocaml` and
`compiler/tests-c` as plugins of a host that it builds with ocaml-emcc (see
its header for its variables). With OCaml 5.5, 188 of the 242 tests that
ocamlc compiles pass. The others use effects or domains, need arguments,
files or C stubs, are known failures of the C backend, or fail the same way
with the plugins built by `ocaml-emcc plugin` (deep recursions without JSPI,
marshaled closures, memprof). The four plugins of ocaml-emcc's
`tests/dynlink`, compiled by this backend, give its expected output.

## Limitations

- Plugins only: a program is still compiled through C.
- OCaml 5, wasm32. Hosts with wasm tail calls, without threads, without
  effect handlers.
- No effect handlers (double translation and `--cps-stack` are refused).
- No backtraces: the debug information is ignored.
- A plugin cannot bring C stubs of its own.
- The code is not optimized beyond what the engine does.
- The code for the segmented stack of JSPI hosts is generated but untested.

## How it works

The backend reuses everything of the C backend up to the generation of C
text (the optimizer of js_of_ocaml, then the analyses of `compiler/lib-c`),
and emits wasm instead. See
[compiler/lib-lwasm/README.md](compiler/lib-lwasm/README.md).

c_of_ocaml is a fork of [js_of_ocaml](https://github.com/ocsigen/js_of_ocaml).
