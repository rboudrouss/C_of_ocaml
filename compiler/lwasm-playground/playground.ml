(* C_of_ocaml compiler
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU Lesser General Public License as published by
 * the Free Software Foundation, with linking exception;
 * either version 2.1 of the License, or (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open Js_of_ocaml

let work = "/work"

let now () =
  Js.float_of_number
    (Js.Unsafe.meth_call (Js.Unsafe.get Js.Unsafe.global "performance") "now" [||])

let write file s = Out_channel.with_open_bin file (fun oc -> output_string oc s)

let count = ref 0

type phase =
  | Ocamlc
  | Lwasm
  | Run

let result ~ok ~log ~unit_name times =
  let ms name t = name, Js.Unsafe.inject (Js.number_of_float t) in
  Js.Unsafe.obj
    (Array.of_list
       ([ "ok", Js.Unsafe.inject (Js.bool ok)
        ; "log", Js.Unsafe.inject (Js.string log)
        ; "unit", Js.Unsafe.inject (Js.string unit_name)
        ]
       @ List.map (fun (n, t) -> ms n t) times))

let compile_and_run source =
  incr count;
  let unit_name = Printf.sprintf "Snippet%d" !count in
  let base = Filename.concat work (String.uncapitalize_ascii unit_name) in
  write (base ^ ".ml") source;
  let buf = Buffer.create 256 in
  let ppf = Format.formatter_of_buffer buf in
  Location.formatter_for_warnings := ppf;
  let times = ref [] in
  let phase = ref Ocamlc in
  let timed name p f =
    phase := p;
    let t = now () in
    let x = f () in
    times := (name, now () -. t) :: !times;
    x
  in
  let ok =
    match
      timed "ocamlc" Ocamlc (fun () ->
          Compile.implementation
            ~start_from:Clflags.Compiler_pass.Parsing
            ~source_file:(base ^ ".ml")
            ~output_prefix:base);
      let code =
        timed "lwasm" Lwasm (fun () ->
            Lwasm_of_ocaml_compiler.Lw_compile.file (base ^ ".cmo"))
      in
      write (base ^ ".wasm") code;
      times := ("size", float_of_int (String.length code)) :: !times;
      timed "run" Run (fun () -> Emcc_dynlink.loadfile (base ^ ".wasm"))
    with
    | () -> true
    | exception e ->
        (match !phase with
        | Ocamlc -> Location.report_exception ppf e
        | Lwasm -> Format.fprintf ppf "c_of_ocaml: %s@." (Printexc.to_string e)
        | Run -> Format.fprintf ppf "Exception: %s@." (Printexc.to_string e));
        false
  in
  flush stdout;
  flush stderr;
  Format.pp_print_flush ppf ();
  result ~ok ~log:(Buffer.contents buf) ~unit_name !times

let () =
  Lwasm_of_ocaml_compiler.Lw_compile.init ();
  Clflags.no_std_include := true;
  Clflags.include_dirs := [ "/stdlib"; work ];
  if not (Sys.file_exists work) then Sys.mkdir work 0o755;
  Js.export
    "lwasmPlayground"
    (Js.Unsafe.obj
       [| ( "run"
          , Js.Unsafe.inject
              (Js.wrap_callback (fun s -> compile_and_run (Js.to_string s))) )
       |])
