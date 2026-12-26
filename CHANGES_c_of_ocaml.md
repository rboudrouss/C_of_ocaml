# Changes of c_of_ocaml

(Those of js_of_ocaml are in [CHANGES.md](CHANGES.md).)

## Unreleased

- With `-DCAMLC_INTERPRETER`, the backtraces go through the frames of the
  bytecode, located by the debug events of the code it loads, and
  `Printexc.get_callstack` gives them. Only the frames of the compiled code
  were in the backtraces.
- With `-DCAMLC_INTERPRETER`, the primitives of the toplevel's `#trace`
  work when the modules `Trace` and `Topmain` are bytecode as well.
- Fix: `caml_dynlink_lookup_symbol` looks up the primitives of the libraries
  the bytecode loads with `caml_dlsym`, as OCaml's, and not with `dlsym`: a
  host adapting the primitives there (their C signatures, in wasm) missed
  those.

## 0.2.0 (2026-12-26)

Based on the same commit of js_of_ocaml as 0.1.0.

- `-o FILE.wasm` emits a wasm module directly, without C (experimental).
- A `--dynlink` program loads bytecode with `Dynlink` when its host links
  the interpreter of libcamlrun and compiles `camlc_runtime.c` with
  `-DCAMLC_INTERPRETER`: the bytecode calls the compiled code and is called
  by it.
- `--version` names the js_of_ocaml it is based on as `git describe`
  does: `0.2.0 (based on js_of_ocaml 6.5.0-62-gbfba9baf)`, 62 commits after
  6.5.0.
- The dead slots of the shadow stack are cleared once before a loop,
  not before each call in it (nucleic 5 % faster).
- A number a function returns boxed is boxed where it is returned, not
  where a loop computes it: a loop summing floats no longer allocates
  (2.8 times faster).
- The float read from an array of unknown kind is boxed inline, not by a
  call to `caml_copy_double`.
- Fix: the dead code elimination of js_of_ocaml removed a
  `caml_update_dummy` whose result was used ("unbound variable").
- Fix: with OCaml 5.5, the write barrier of the compiled code darkened
  the overwritten value while the major GC was sweeping, before it marks,
  which corrupted the heap (a `Hashtbl` of 300 000 entries crashed or lost
  entries, depending on the size of the minor heap).
- Fix: with OCaml 5, the exception of the last backtrace was not updated
  by the minor GC, which corrupted the heap of a program compiled with
  `-g`, recording backtraces and linked with `threads` (ocaml-lsp crashed
  on large files), and lost the backtrace of exceptions raised again.
- Fix: the reentry of the toplevel loops passed the exception of a handler
  of the loop on its normal exit, where it is unbound ("unbound variable"
  in a plugin compiled with `--cps-stack`).

## 0.1.0 (2026-11-25)

Based on js_of_ocaml master
[bfba9baf](https://github.com/ocsigen/js_of_ocaml/commit/bfba9bafc4b6cfbb8b7f496f1c805f5d948c79f4)
(after 6.5.0).

First release, for ocaml-emcc: OCaml bytecode executables and plugins
compiled to C, for wasm32 and wasm64, with OCaml 4.13 to 5.5.
