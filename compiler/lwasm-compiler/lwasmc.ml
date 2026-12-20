(* The wasm backend for a program built by ocaml-emcc (its
   --arbitrary-bytecode compiled): compiled to wasm by itself and loaded by
   the program as a whole program, it registers the function compiling a
   .cmo or .cma file to a plugin. The options are those of the program,
   separated by spaces. The result is the empty string, or the error. *)

open Js_of_ocaml_compiler

let compile input output options =
  match
    let effects = ref None in
    List.iter
      (function
        | "double-translation" -> effects := Some `Double_translation
        | "cps-stack" -> Config.Flag.enable "cps-recursions"
        | _ -> ())
      (String.split_on_char ' ' options);
    let code = Lwasm_of_ocaml_compiler.Lw_compile.file ?effects:!effects input in
    let oc = open_out_bin output in
    output_string oc code;
    close_out oc
  with
  | () -> ""
  | exception e -> Printexc.to_string e

let () =
  Lwasm_of_ocaml_compiler.Lw_compile.init ();
  Callback.register "c_of_ocaml.lwasm_compile" compile
