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
- With double translation (`--effects double-translation`, `--cps-stack`),
  `lw_func.ml` translates the CPS versions of the functions like the
  others, and the closures hold the code pointer of the CPS version after
  the closure info (`camlc_no_cps`, from the host, for the functions
  without one). CPS calls are `return_call`, so unlike the C code they need
  no trampoline, but for one path: an unknown function applied to more or
  fewer arguments than its arity goes through `camlc_applyv_cps` of the
  host, which is not a tail call, so `camlc_apply_cpsN_slow` decrements
  `camlc_cps_depth` and bounces to the trampoline as the C code does. A CPS
  call of a function without CPS version calls it in direct style, with
  the continuation on the shadow stack, then calls the continuation. With
  `--cps-stack`, a function past the segment limit calls `camlc_c_N`, which
  runs its CPS version on the heap (`camlc_cps_stack`).
- `lw_compile.ml` is the entry point (`.cmo`, `.cma` or a linked program),
  also used by the in-browser playground (`compiler/lwasm-playground`).

## Performance

V8 compiles wasm in two tiers: Liftoff, a baseline compiler, then TurboFan.
Unlike LLVM for the C backend, neither optimizes much, so the backend does
some of the work itself:

- No on-stack replacement: V8 swaps in the TurboFan code of a function only
  at its next call, so a function running a long loop (the toplevel of a
  program, `main`) stays in Liftoff, 2 to 3 times slower. For each outermost
  loop header of a function, outside exception handlers, `lw_func.ml` emits
  a copy of the function starting at that header, taking the live variables
  as parameters. A counter decremented at the header jumps to it
  (`return_call`) every 10000 iterations, and from it to itself: each jump
  is a new call, which runs the optimized code once it is ready. Not for
  a loop calling the function itself (`tak`), which is entered often
  enough.
- No value stays in a register across a call in V8's code, and TurboFan
  then tends to spill it on the hot paths too: a cold call in a hot loop (raising `Invalid_argument "index out of bounds"`)
  slows the whole loop down, twice for a quicksort. The checks that raise
  outside an exception handler branch to code at the end of the function
  instead, shared by the checks of the same kind. Other cold paths (the
  minor GC, polling, the stack checks, the OSR counter) are marked as such
  with branch hints (`metadata.code.branch_hint`, used by V8 since 13.x).
- An application of an unknown function checks its arity and calls its
  code inline, as `camlc_applyN` does in C, rather than calling
  `camlc_applyN`: V8 inlines an indirect call speculatively, from the
  functions it has seen called there, which works at each call site but not
  in a function shared by all of them (method calls, 1.7 times faster).
- The size of an array is read once, where the array is defined, for its
  bound checks (LLVM moves the read out of the loops).
- `lw_opt.ml`: the imported globals (`__memory_base`, the GOT) used several
  times in a function are read once, as is the pointer to the domain state.
  A peephole pass folds constants, folds constant offsets into loads and
  stores, and branches on comparisons instead of materializing OCaml
  booleans.
- Small leaf functions (no loop, no closure, not recursive) are inlined by
  js_of_ocaml's inliner (`--enable inline-small`, the default with this
  backend), which LLVM does for the C backend.
- The write barrier stores directly when the old and the new values are
  both integers.
- After a call or an allocation, a variable is reloaded from the shadow
  stack only if it is used before the next one (or at the end of the
  block): the C backend reloads all of them and lets LLVM remove the dead
  loads. With 2700 array literals in one function (crout_decomposition),
  that made the module 9 MB instead of 360 KB.
- The generic accesses compiled inline, as in `camlc.h`: a bigarray of
  unknown kind (C layout, kinds without boxing), the float of an array of
  unknown kind (boxed by an inline allocation, not `caml_copy_double`),
  the store into an array of unknown kind. A call to a function of the host
  is slower than within a module (qr_decomposition 4 times faster).
