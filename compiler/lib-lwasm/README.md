# The wasm backend of c_of_ocaml (plugins)

> Experimental, mostly vibe-coded and not actively maintained: it lives on
> the `exp-linear-wasm` branch only (see the top-level [README](../../README.md)).

`c_of_ocaml plugin.cma -o plugin.wasm` compiles a `.cmo` or `.cma` directly
to an emscripten side module, without C and without emcc. The module follows
the ABI of the plugins that ocaml-emcc builds from the C code of c_of_ocaml
(`ocaml-emcc plugin`). An unchanged program linked by ocaml-emcc with
`--dynlink` loads it with `Emcc_dynlink.loadfile` or `Emcc_dynlink.load_url`.

c_of_ocaml is an OCaml program, so it can run in wasm itself (for example
`ocaml-emcc link --interpreted c_of_ocaml.bc`). The step from bytecode to a
loadable plugin then needs no native toolchain. This is the starting point
for compiling OCaml in the browser and loading arbitrary `.cma` files as
plugins.

## How it works

The bytecode goes through the same pipeline as the C backend: the
optimizations of js_of_ocaml, then the passes and analyses of `compiler/lib-c`
(closure conversion, globals, typing of unboxed numbers, frames on the shadow
stack, polls, which functions raise). `Generate.prepare` and
`C_function.analyze` expose them. This library replaces only the emission of
C text:

- `lw_func.ml` translates each function as `C_function`/`C_translate` do,
  into wasm instructions. The blocks are structured with Ramsey's algorithm
  (`lw_struct.ml`), and exception handlers become merge nodes. Tail calls are
  `return_call`.
- `lw_prim.ml` translates the primitives as `C_primitives` does, and checks
  that it gives each primitive the same classification.
- `lw_rt.ml` inlines the macros of `runtime/c/camlc.h` (allocation, write
  barrier, boxing) with the offsets that clang uses on wasm32.
- `lw_data.ml` builds the static data. `lw_generate.ml` builds the tables of
  the plugin (`struct camlc_plugin`), `camlc_applyN`, and the exports of a
  side module (`camlc_plugin_init`, `ocaml_emcc_plugin_entry`,
  `__wasm_apply_data_relocs`).
- `lw_wasm.ml` encodes the binary (`dylink.0`, relocations of the data against
  `__memory_base` and `__table_base`, `GOT.mem`/`GOT.func` imports). It also
  coalesces locals, which keeps the frames of the engine small (deep
  recursions).

## Limits

- OCaml 5, wasm32 only. The host must use wasm tail calls (not
  `--no-tail-calls`) and must not use `--threads`.
- No effect handlers: double translation and `--cps-stack` are refused.
- No backtraces: debug information is ignored.
- Without optimization of its own, the code relies on the engine.
- The segments of a JSPI host (`camlc_segment`) are generated but untested.

## Tests

`tools/lwasm_tests.sh` runs `compiler/tests-ocaml` and `compiler/tests-c` as
plugins of a host that it builds with ocaml-emcc. With OCaml 5.5, 188 of
the 242 tests that ocamlc compiles pass.
The failures are the tests that use effects or domains, those that need
arguments, files or C stubs, the known failures of the C backend, and tests
that fail the same way with the plugins built by ocaml-emcc (deep recursions
without JSPI, marshaled closures, memprof). On small programs, the plugins
are 3 to 4 times smaller than those built by emcc, compile in milliseconds,
and run about as fast.
