# Changes of c_of_ocaml

(Those of js_of_ocaml are in [CHANGES.md](CHANGES.md).)

## 0.2.0 (unreleased)

Based on js_of_ocaml master
[ad17201d](https://github.com/ocsigen/js_of_ocaml/commit/ad17201d3ee52404b616871a7842aea6218155bd)
(after 6.5.0).

- `--version` names the js_of_ocaml it is based on as `git describe`
  does: `0.2.0 (based on js_of_ocaml 6.5.0-313-gad17201d)`, 313 commits
  after 6.5.0.
- The dead slots of the shadow stack are cleared once before a loop,
  not before each call in it (nucleic 5 % faster).
- A number a function returns boxed is boxed where it is returned, not
  where a loop computes it: a loop summing floats no longer allocates
  (2.8 times faster).

## 0.1.0 (2026-11-25)

Based on js_of_ocaml master
[bfba9baf](https://github.com/ocsigen/js_of_ocaml/commit/bfba9bafc4b6cfbb8b7f496f1c805f5d948c79f4)
(after 6.5.0).

First release, for ocaml-emcc: OCaml bytecode executables and plugins
compiled to C, for wasm32 and wasm64, with OCaml 4.13 to 5.5.
