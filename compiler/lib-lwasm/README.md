# The wasm backend of c_of_ocaml (plugins)

> Experimental, mostly vibe-coded and not actively maintained: it lives on
> the `exp-linear-wasm` branch only (see the top-level [README](../../README.md)).

The top-level README covers what this backend is for, how to use it, its
status and its limits. This one covers its internals.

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
