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

open! Stdlib

let init () =
  Config.set_target `C;
  Config.Flag.enable "inline-small";
  C_purity.register ()

let interfaces imports =
  let t = String.Hashtbl.create 64 in
  List.iter imports ~f:(fun i ->
      match Ocaml_compiler.Import_info.crc i with
      | None -> ()
      | Some crc -> (
          let name = Ocaml_compiler.Import_info.name i in
          let crc = Digest.to_hex crc in
          match String.Hashtbl.find_opt t name with
          | Some crc' when not (String.equal crc crc') ->
              failwith
                (Printf.sprintf
                   "c_of_ocaml: inconsistent assumptions over interface %s"
                   name)
          | _ -> String.Hashtbl.replace t name crc));
  List.sort
    ~cmp:(fun (a, _) (b, _) -> String.compare a b)
    (String.Hashtbl.fold (fun n crc acc -> (n, crc) :: acc) t [])

let performs_effects (p : Code.program) =
  let uses p =
    Code.Addr.Map.fold
      (fun _ (block : Code.block) acc ->
        acc
        || List.exists block.body ~f:(function
          | Code.Let
              ( _
              , Prim
                  ( Extern
                      ( ( "%perform"
                        | "%reperform"
                        | "%resume"
                        | "%with_stack"
                        | "%with_stack_bind" )
                      , _ )
                  , _ ) ) -> true
          | _ -> false))
      p.Code.blocks
      false
  in
  uses p && uses (fst (Deadcode.f (Pure_fun.f p) p))

let channel ?(profile = Profile.O1) ?(toplevel_chunk_size = 2000) ?effects ic =
  if Ocaml_version.compare Ocaml_version.current [ 5; 0 ] < 0
  then failwith "c_of_ocaml: the wasm backend needs OCaml 5";
  let program, one, imports =
    match Parse_bytecode.from_channel ic with
    | `Exe ->
        ( true
        , Parse_bytecode.from_exe
            ~includes:[]
            ~include_cmis:false
            ~link_info:false
            ~linkall:false
            ~debug:false
            ic
        , [] )
    | `Cmo unit ->
        ( false
        , Parse_bytecode.from_cmo ~debug:false unit ic
        , Ocaml_compiler.Cmo_format.imports unit )
    | `Cma lib ->
        ( false
        , Parse_bytecode.from_cma ~debug:false lib ic
        , List.concat_map lib.Cmo_format.lib_units ~f:Ocaml_compiler.Cmo_format.imports )
  in
  let interfaces = interfaces imports in
  let double_translation =
    match effects with
    | Some `Double_translation -> true
    | Some `Disabled -> false
    | None -> Config.Flag.cps_recursions ()
  in
  if program && (not double_translation) && performs_effects one.code
  then
    failwith
      "c_of_ocaml: the program performs effects, compile it and its host with \
       --effects=double-translation";
  Config.set_effects_backend
    (if double_translation then `Double_translation else `Disabled);
  let optimized, global_flow_data =
    Driver.optimize_for_wasm ~profile ~shapes:false one.code
  in
  let p, closures = Closure_conversion.f optimized.program in
  Lw_generate.f
    p
    ~program
    ~interfaces
    ~global_flow_data
    ~deadcode_sentinel:optimized.deadcode_sentinel
    ~in_cps:optimized.in_cps
    ~trampolined_calls:optimized.trampolined_calls
    ~toplevel_chunk_size
    closures

let file ?profile ?toplevel_chunk_size ?effects name =
  let ic = open_in_bin name in
  Fun.protect
    ~finally:(fun () -> close_in ic)
    (fun () -> channel ?profile ?toplevel_chunk_size ?effects ic)
