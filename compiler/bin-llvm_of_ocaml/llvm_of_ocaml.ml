(* Llvm_of_ocaml compiler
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

(* llvm_of_ocaml: compiles an OCaml bytecode executable to native code
   through LLVM *)

open! Stdlib
open Llvm_of_ocaml_compiler

let times = Debug.find "times"

let usage = "Usage: llvm_of_ocaml [options] program.bc -o program[.ll]"

let pure_primitives =
  [ "%int_add"
  ; "%int_sub"
  ; "%int_mul"
  ; "%int_neg"
  ; "%int_and"
  ; "%int_or"
  ; "%int_xor"
  ; "%int_lsl"
  ; "%int_lsr"
  ; "%int_asr"
  ; "%direct_obj_tag"
  ; "caml_int_compare"
  ; "caml_bswap16"
  ; "caml_string_compare"
  ; "caml_string_equal"
  ; "caml_string_notequal"
  ; "caml_string_lessthan"
  ; "caml_string_lessequal"
  ; "caml_string_greaterthan"
  ; "caml_string_greaterequal"
  ; "caml_ml_string_length"
  ; "caml_ml_bytes_length"
  ; "caml_string_unsafe_get"
  ; "caml_string_concat"
  ; "caml_bytes_of_string"
  ; "caml_string_of_bytes"
  ; "caml_obj_tag"
  ; "caml_hash"
  ; "caml_lazy_make_forward"
  ; "caml_sys_const_backend_type"
  ; "caml_sys_const_big_endian"
  ; "caml_sys_const_int_size"
  ; "caml_sys_const_max_wosize"
  ; "caml_sys_const_ostype_cygwin"
  ; "caml_sys_const_ostype_unix"
  ; "caml_sys_const_ostype_win32"
  ; "caml_sys_const_word_size"
  ; "caml_sys_const_naked_pointers_checked"
  ; "caml_sys_const_runtime5"
  ]
  @ List.map
      ~f:(fun f -> "caml_" ^ f ^ "_float")
      [ "add"
      ; "sub"
      ; "mul"
      ; "div"
      ; "neg"
      ; "abs"
      ; "sqrt"
      ; "cbrt"
      ; "exp"
      ; "exp2"
      ; "expm1"
      ; "log"
      ; "log10"
      ; "log1p"
      ; "log2"
      ; "sin"
      ; "cos"
      ; "tan"
      ; "asin"
      ; "acos"
      ; "atan"
      ; "atan2"
      ; "sinh"
      ; "cosh"
      ; "tanh"
      ; "asinh"
      ; "acosh"
      ; "atanh"
      ; "erf"
      ; "erfc"
      ; "floor"
      ; "ceil"
      ; "trunc"
      ; "round"
      ; "fmod"
      ; "power"
      ; "hypot"
      ; "copysign"
      ; "ldexp"
      ; "frexp"
      ; "modf"
      ; "nextafter"
      ; "fma"
      ; "signbit"
      ; "classify"
      ; "eq"
      ; "neq"
      ; "lt"
      ; "le"
      ; "gt"
      ; "ge"
      ]
  @ [ "caml_float_of_int"; "caml_int_of_float"; "caml_float_compare" ]
  @ List.concat_map
      ~f:(fun t ->
        List.map
          ~f:(fun f -> Printf.sprintf "caml_%s_%s" t f)
          [ "add"
          ; "sub"
          ; "mul"
          ; "neg"
          ; "and"
          ; "or"
          ; "xor"
          ; "shift_left"
          ; "shift_right"
          ; "shift_right_unsigned"
          ; "of_int"
          ; "to_int"
          ; "of_float"
          ; "to_float"
          ; "of_int32"
          ; "to_int32"
          ; "of_nativeint"
          ; "to_nativeint"
          ; "bits_of_float"
          ; "float_of_bits"
          ; "compare"
          ; "bswap"
          ])
      [ "int64"; "int32"; "nativeint" ]

(* Primitives without side effects reading mutable data *)
let mutable_primitives =
  [ "caml_bytes_unsafe_get"; "caml_array_unsafe_get"; "caml_floatarray_unsafe_get" ]

let register_primitives () =
  List.iter ~f:(fun name -> Primitive.register name `Pure None None) pure_primitives;
  List.iter ~f:(fun name -> Primitive.register name `Mutable None None) mutable_primitives

(* The sections of a bytecode executable *)
let read_sections ic =
  let len = in_channel_length ic in
  seek_in ic (len - 16);
  let num = input_binary_int ic in
  let toc = len - 16 - (num * 8) in
  seek_in ic toc;
  let descrs =
    List.init ~len:num ~f:(fun _ ->
        let name = really_input_string ic 4 in
        let size = input_binary_int ic in
        name, size)
  in
  let pos = ref toc in
  let l =
    List.rev_map (List.rev descrs) ~f:(fun (name, size) ->
        pos := !pos - size;
        name, !pos, size)
  in
  List.map l ~f:(fun (name, pos, size) ->
      seek_in ic pos;
      name, really_input_string ic size)

let section name sections =
  List.find_map sections ~f:(fun (n, s) -> if String.equal n name then Some s else None)

let split_nul s =
  List.filter (String.split_on_char ~sep:'\000' s) ~f:(fun s -> not (String.equal s ""))

let run cmd =
  if Option.is_some (Sys.getenv_opt "LLVM_OF_OCAML_VERBOSE") then prerr_endline cmd;
  match Sys.command cmd with
  | 0 -> ()
  | n -> failwith (Printf.sprintf "llvm_of_ocaml: command failed (%d): %s" n cmd)

let quote = Filename.quote

(* The number of processors *)
let cpu_count () =
  match open_in_text "/proc/cpuinfo" with
  | exception Sys_error _ -> 1
  | ic ->
      let n = ref 0 in
      (try
         while true do
           let l = input_line ic in
           if String.length l > 9 && String.equal (String.sub l ~pos:0 ~len:9) "processor"
           then incr n
         done
       with End_of_file -> ());
      close_in ic;
      max 1 !n

(* Run the commands at once *)
let run_parallel cmds =
  let verbose = Option.is_some (Sys.getenv_opt "LLVM_OF_OCAML_VERBOSE") in
  let pids =
    List.map cmds ~f:(fun cmd ->
        if verbose then prerr_endline cmd;
        ( Unix.create_process
            "/bin/sh"
            [| "/bin/sh"; "-c"; cmd |]
            Unix.stdin
            Unix.stdout
            Unix.stderr
        , cmd ))
  in
  List.iter pids ~f:(fun (pid, cmd) ->
      match Unix.waitpid [] pid with
      | _, Unix.WEXITED 0 -> ()
      | _ -> failwith (Printf.sprintf "llvm_of_ocaml: command failed: %s" cmd))

let readelf =
  lazy
    (if Sys.command "command -v llvm-readelf > /dev/null 2>&1" = 0
     then "llvm-readelf"
     else "readelf")

(* The shared libraries a stub library depends on (libgmp.so.10 for
   dllzarith.so), which its static version needs *)
let needed_libraries so =
  let ic =
    Unix.open_process_in
      (Printf.sprintf "%s -d %s 2>/dev/null" (Lazy.force readelf) (Filename.quote so))
  in
  let is_system l =
    List.exists [ "libc."; "ld-linux"; "libm."; "libdl."; "libpthread." ] ~f:(fun p ->
        String.length l >= String.length p
        && String.equal (String.sub l ~pos:0 ~len:(String.length p)) p)
  in
  let rec read acc =
    match input_line ic with
    | exception End_of_file -> List.rev acc
    | l -> (
        match String.index_opt l '[', String.rindex_opt l ']' with
        | Some i, Some j
          when j > i
               && List.exists
                    (String.split_on_char ~sep:' ' l)
                    ~f:(String.equal "(NEEDED)") ->
            let lib = String.sub l ~pos:(i + 1) ~len:(j - i - 1) in
            read (if is_system lib then acc else ("-l:" ^ lib) :: acc)
        | _ -> read acc)
  in
  let l = read [] in
  ignore (Unix.close_process_in ic);
  l

(* The static libraries of the C stubs of the shared libraries the
   bytecode executable loads (dllNAME.so -> libNAME.a), and the shared
   libraries they need *)
(* The library of OCaml (of the target), the search path of ocamlrun, and
   the directories of the packages of the switch *)
let library_dirs ~ocaml_lib sections =
  let env =
    match Sys.getenv_opt "CAML_LD_LIBRARY_PATH" with
    | Some p ->
        List.filter (String.split_on_char ~sep:':' p) ~f:(fun d ->
            not (String.equal d ""))
    | None -> []
  in
  let ld_conf =
    try
      let ic = open_in_text (Filename.concat ocaml_lib "ld.conf") in
      let rec lines acc =
        match input_line ic with
        | l -> lines (if String.equal l "" then acc else l :: acc)
        | exception End_of_file ->
            close_in ic;
            List.rev acc
      in
      lines []
    with Sys_error _ -> []
  in
  let dirs =
    [ ocaml_lib; Filename.concat ocaml_lib "stublibs" ]
    @ env
    @ (match section "DLPT" sections with
      | Some s -> split_nul s
      | None -> [])
    @ ld_conf
  in
  let site = Filename.dirname ocaml_lib in
  let rec subdirs depth d =
    if depth = 0
    then []
    else
      try
        Array.to_list (Sys.readdir d)
        |> List.sort ~cmp:String.compare
        |> List.map ~f:(Filename.concat d)
        |> List.filter ~f:(fun d -> try Sys.is_directory d with Sys_error _ -> false)
        |> List.concat_map ~f:(fun d -> d :: subdirs (depth - 1) d)
      with Sys_error _ -> []
  in
  let packages = subdirs 3 site in
  dirs @ List.map dirs ~f:Filename.dirname @ packages

let native_repr (r : Ocaml_common.Primitive.native_repr) : Ll_target.native_repr =
  match r with
  | Same_as_ocaml_repr -> Value
  | Unboxed_float -> Float
  | Unboxed_integer Pint64 -> Int64
  | Unboxed_integer Pint32 -> Int32
  | Unboxed_integer Pnativeint -> Nativeint
  | Untagged_immediate -> Untagged

let add_noalloc acc (p : Ocaml_common.Primitive.description) =
  if p.prim_alloc || StringMap.mem p.prim_name acc
  then acc
  else
    StringMap.add
      p.prim_name
      ( (if String.equal p.prim_native_name "" then p.prim_name else p.prim_native_name)
      , List.map p.prim_native_repr_args ~f:native_repr
      , native_repr p.prim_native_repr_res )
      acc

(* The primitives declared [@@noalloc] by the interfaces of the program,
   found next to its libraries (an interface is used only if its digest is
   the one the program was linked with), and by the implementations of the
   standard library *)
let noalloc_primitives ~ocaml_lib sections =
  match section "CRCS" sections with
  | None -> StringMap.empty
  | Some crcs ->
      let crcs : Ocaml_compiler.Import_info.table = Marshal.from_string crcs 0 in
      let dirs = library_dirs ~ocaml_lib sections in
      let objs d =
        try
          Array.to_list (Sys.readdir d)
          |> List.filter ~f:(fun f -> Filename.check_suffix f ".objs")
          |> List.map ~f:(fun f -> Filename.concat (Filename.concat d f) "byte")
        with Sys_error _ -> []
      in
      let dirs = dirs @ List.concat_map dirs ~f:objs in
      let cmis = String.Hashtbl.create 1024 in
      List.iter (List.rev dirs) ~f:(fun d ->
          try
            Array.iter (Sys.readdir d) ~f:(fun f ->
                if Filename.check_suffix f ".cmi"
                then String.Hashtbl.add cmis f (Filename.concat d f))
          with Sys_error _ -> ());
      let rec signature acc items =
        List.fold_left items ~init:acc ~f:(fun acc (item : Types.signature_item) ->
            match item with
            | Sig_value (_, { val_kind = Val_prim p; _ }, _) -> add_noalloc acc p
            | Sig_module (_, _, { md_type = Mty_signature s; _ }, _, _) -> signature acc s
            | _ -> acc)
      in
      let rec structure acc items =
        List.fold_left items ~init:acc ~f:(fun acc (item : Typedtree.structure_item) ->
            match item.str_desc with
            | Tstr_primitive { val_val = { val_kind = Val_prim p; _ }; _ } ->
                add_noalloc acc p
            | Tstr_module { mb_expr = { mod_desc = Tmod_structure s; _ }; _ } ->
                structure acc s.str_items
            | _ -> acc)
      in
      let implementation acc cmi =
        let cmt = Filename.remove_extension cmi ^ ".cmt" in
        if String.equal (Filename.dirname cmi) ocaml_lib && Sys.file_exists cmt
        then
          try
            match (Cmt_format.read_cmt cmt).cmt_annots with
            | Implementation s -> structure acc s.str_items
            | _ -> acc
          with _ -> acc
        else acc
      in
      List.fold_left
        (Ocaml_compiler.Import_info.to_list crcs)
        ~init:StringMap.empty
        ~f:(fun acc info ->
          let name = Ocaml_compiler.Import_info.name info in
          match Ocaml_compiler.Import_info.crc info with
          | None -> acc
          | Some crc -> (
              let files =
                List.concat_map
                  [ String.uncapitalize_ascii name ^ ".cmi"; name ^ ".cmi" ]
                  ~f:(String.Hashtbl.find_all cmis)
              in
              let matching f =
                try
                  let cmi = Cmi_format.read_cmi f in
                  List.find_map cmi.cmi_crcs ~f:(function
                    | n, Some c when String.equal n name && String.equal c crc ->
                        Some (f, cmi.cmi_sign)
                    | _ -> None)
                with _ -> None
              in
              match List.find_map files ~f:matching with
              | Some (f, s) -> implementation (signature acc s) f
              | None -> acc))

let stub_libraries ~ocaml_lib sections =
  let dirs = library_dirs ~ocaml_lib sections in
  let find f = List.find_opt dirs ~f:(fun d -> Sys.file_exists (Filename.concat d f)) in
  match section "DLLS" sections with
  | None -> [], []
  | Some s ->
      let libs =
        List.map (split_nul s) ~f:(fun dll ->
            let base = Filename.remove_extension dll in
            let strip p s =
              let n = String.length p in
              if String.length s > n && String.equal (String.sub s ~pos:0 ~len:n) p
              then String.sub s ~pos:n ~len:(String.length s - n)
              else s
            in
            let base = strip "-l" (strip "-" (strip ":" base)) in
            let base =
              if
                String.length base > 3
                && String.equal (String.sub base ~pos:0 ~len:3) "dll"
              then String.sub base ~pos:3 ~len:(String.length base - 3)
              else base
            in
            let lib = "lib" ^ base ^ ".a" in
            let so = "dll" ^ base ^ ".so" in
            let needed =
              match find so with
              | Some d -> needed_libraries (Filename.concat d so)
              | None -> []
            in
            match find lib with
            | Some d -> Filename.concat d lib, needed
            | None ->
                failwith (Printf.sprintf "llvm_of_ocaml: cannot find %s for %s" lib dll))
      in
      ( List.map libs ~f:fst
      , List.fold_left (List.concat_map libs ~f:snd) ~init:[] ~f:(fun acc l ->
            if List.mem ~eq:String.equal l acc then acc else acc @ [ l ]) )

(* The configuration of the OCaml compiler in PATH (ocamlc -config) *)
let ocaml_config () =
  let ic = Unix.open_process_in "ocamlc -config" in
  let rec read acc =
    match input_line ic with
    | exception End_of_file -> List.rev acc
    | l -> (
        match String.index_opt l ':' with
        | Some i ->
            read
              (( String.sub l ~pos:0 ~len:i
               , String.trim (String.sub l ~pos:(i + 1) ~len:(String.length l - i - 1)) )
              :: acc)
        | None -> read acc)
  in
  let l = read [] in
  ignore (Unix.close_process_in ic);
  l

let compile ~input_file ~ocaml_lib ~profile =
  let ic = open_in_bin input_file in
  let sections = read_sections ic in
  Ll_target.noalloc_primitives := noalloc_primitives ~ocaml_lib sections;
  Ll_target.stdlib_override :=
    Option.map (section "OSLD" sections) ~f:(fun s ->
        match String.index_opt s '\000' with
        | Some i -> String.sub s ~pos:0 ~len:i
        | None -> s);
  seek_in ic 0;
  let debug = Parse_bytecode.has_debug_section ic in
  (* Backtraces with locations when the bytecode has debug events (ocamlc
     -g) *)
  if debug then Config.Flag.enable "debuginfo";
  seek_in ic 0;
  ignore (Parse_bytecode.from_channel ic);
  seek_in ic 0;
  let one =
    Parse_bytecode.from_exe
      ~includes:[]
      ~include_cmis:false
      ~link_info:false
      ~linkall:false
      ~debug
      ic
  in
  close_in ic;
  Config.set_effects_backend `Disabled;
  let optimized, global_flow_data =
    Driver.optimize_for_wasm ~profile ~shapes:false one.code
  in
  let t = Timer.make () in
  let p, closures = C_of_ocaml_compiler.Closure_conversion.f optimized.program in
  let ll =
    Ll_generate.f
      p
      ~global_flow_data
      ~deadcode_sentinel:optimized.deadcode_sentinel
      ~debug_info:debug
      closures
  in
  if times () then Format.eprintf "  code generation: %a@." Timer.print t;
  ll, sections

let read_file name =
  let ic = open_in_bin name in
  let s = really_input_string ic (in_channel_length ic) in
  close_in ic;
  s

(* No vectorizer of straight-line code: its vectors of values are not
   handled by the rewriting of statepoints of LLVM 23, and a vector read of
   fields just written one by one stalls the processor (nbody on Zen) *)

(* The tail calls left after the optimizations need no statepoint: their
   frame is gone. They are marked once the inlining is done, which turns the
   tail calls of the functions inlined into plain calls *)
let mark_tail_calls ll =
  let b = Buffer.create (String.length ll + 65536) in
  let alloc_fn = Str.regexp_string "@camll_alloc_fn(" in
  List.iter (String.split_on_char ~sep:'\n' ll) ~f:(fun l ->
      (* The allocations left are made by [camll_alloc], inlined *)
      let l =
        if String.length l > 8 && String.equal (String.sub l ~pos:0 ~len:8) "declare "
        then l
        else Str.global_replace alloc_fn "@camll_alloc(" l
      in
      (match Str.search_forward (Str.regexp_string " musttail call ") l 0 with
      | exception Not_found -> Buffer.add_string b l
      | _ ->
          (* Before the metadata, if any *)
          let i =
            match Str.search_forward (Str.regexp ")[^)]*, ![a-z]") l 0 with
            | exception Not_found -> String.length l
            | i -> String.index_from l i ','
          in
          Buffer.add_string b (String.sub l ~pos:0 ~len:i);
          Buffer.add_string b " \"gc-leaf-function\"";
          Buffer.add_string b (String.sub l ~pos:i ~len:(String.length l - i)));
      Buffer.add_char b '\n');
  Buffer.contents b

(* The first line of the output of a command *)
let command_output cmd =
  let ic = Unix.open_process_in cmd in
  let l = try input_line ic with End_of_file -> "" in
  ignore (Unix.close_process_in ic);
  l

(* The data layout of the target of the C compiler *)
let clang_datalayout cc target_flags =
  let ic =
    Unix.open_process_in
      (Printf.sprintf
         "%s %s -x c -S -emit-llvm -o - /dev/null 2>/dev/null"
         cc
         target_flags)
  in
  let rec find () =
    match input_line ic with
    | exception End_of_file ->
        failwith "llvm_of_ocaml: cannot find the data layout of the target"
    | l -> (
        match String.index_opt l '"' with
        | Some i
          when String.length l > 17
               && String.equal (String.sub l ~pos:0 ~len:17) "target datalayout" ->
            String.sub l ~pos:(i + 1) ~len:(String.rindex l '"' - i - 1)
        | _ -> find ())
  in
  let d = find () in
  ignore (Unix.close_process_in ic);
  d

(* A variable of the Makefile.config of OCaml in [dir] *)
let makefile_config dir name =
  match open_in_text (Filename.concat dir "Makefile.config") with
  | exception Sys_error _ -> None
  | ic ->
      let prefix = name ^ "=" in
      let rec find () =
        match input_line ic with
        | exception End_of_file -> None
        | l ->
            if
              String.length l >= String.length prefix
              && String.equal (String.sub l ~pos:0 ~len:(String.length prefix)) prefix
            then
              Some
                (String.sub
                   l
                   ~pos:(String.length prefix)
                   ~len:(String.length l - String.length prefix))
            else find ()
      in
      let r = find () in
      close_in ic;
      r

(* llvm-objcopy knows all the targets of LLVM *)
let objcopy =
  if Sys.command "command -v llvm-objcopy > /dev/null 2>&1" = 0
  then "llvm-objcopy"
  else "objcopy"

let write_file name s =
  let oc = open_out_bin name in
  output_string oc s;
  close_out oc

let () =
  let input_file = ref None in
  let output_file = ref None in
  let profile = ref Profile.O1 in
  let cc = ref "clang" in
  let opt = ref "opt" in
  let llc = ref "llc" in
  let llvm_split = ref "llvm-split" in
  let jobs = ref (min 8 (cpu_count ())) in
  let level = ref 3 in
  let cclibs = ref [] in
  let ccopts = ref [] in
  let keep = ref None in
  let runtime_object = ref None in
  let target = ref None in
  let sysroot = ref None in
  let target_lib = ref None in
  let params_set = ref [] in
  let flag set name = try set name with Failure msg -> raise (Arg.Bad msg) in
  let spec =
    [ ( "-o"
      , Arg.String (fun s -> output_file := Some s)
      , "FILE The executable, or the LLVM IR if FILE ends with .ll" )
    ; ( "--opt"
      , Arg.Int
          (fun n ->
            match Profile.of_int n with
            | Some p -> profile := p
            | None -> raise (Arg.Bad "--opt: expected 1, 2 or 3"))
      , "N Optimization profile of the intermediate code (1, 2 or 3)" )
    ; "-O", Arg.Set_int level, "N Optimization level of LLVM (default 3)"
    ; "--cc", Arg.Set_string cc, "CC The C compiler and linker (default clang)"
    ; "--opt-tool", Arg.Set_string opt, "OPT The LLVM optimizer (default opt)"
    ; "--llc", Arg.Set_string llc, "LLC The LLVM compiler (default llc)"
    ; "-j", Arg.Set_int jobs, "N Compile N parts of a large program in parallel"
    ; "-cclib", Arg.String (fun s -> cclibs := s :: !cclibs), "OPT Pass OPT to the linker"
    ; ( "-ccopt"
      , Arg.String (fun s -> ccopts := s :: !ccopts)
      , "OPT Pass OPT to the C compiler" )
    ; ( "--runtime-object"
      , Arg.String (fun s -> runtime_object := Some s)
      , "FILE The runtime support, already compiled (from camll_runtime.c)" )
    ; ( "--runtime-files"
      , Arg.String
          (fun d ->
            List.iter Runtime_files.files ~f:(fun (name, contents) ->
                write_file (Filename.concat d name) contents);
            exit 0)
      , "DIR Write the C runtime support to DIR and exit" )
    ; ( "--keep"
      , Arg.String (fun s -> keep := Some s)
      , "DIR Keep the intermediate files in DIR" )
    ; ( "--portable"
      , Arg.Set Ll_target.portable
      , " No assumption on the architecture: the frames are found with the unwind \
         tables, the fibers switched with ucontext" )
    ; ( "--target"
      , Arg.String (fun s -> target := Some s)
      , "TRIPLE Compile for TRIPLE (implies --portable, unless x86_64 or i686)" )
    ; ( "--sysroot"
      , Arg.String (fun s -> sysroot := Some s)
      , "DIR The system root of the target" )
    ; ( "--target-lib"
      , Arg.String (fun s -> target_lib := Some s)
      , "DIR The library of OCaml compiled for the target (caml/, libcamlrun.a, \
         Makefile.config)" )
    ; ( "--set"
      , Arg.String
          (fun s ->
            match String.index_opt s '=' with
            | Some i ->
                let name = String.sub s ~pos:0 ~len:i in
                params_set := name :: !params_set;
                Config.Param.set
                  name
                  (String.sub s ~pos:(i + 1) ~len:(String.length s - i - 1))
            | None -> raise (Arg.Bad "--set: expected NAME=VALUE"))
      , "NAME=VALUE Set the parameter NAME of the optimizations" )
    ; "--debug", Arg.String Debug.enable, "NAME Enable the debug output NAME"
    ; "--enable", Arg.String (flag Config.Flag.enable), "OPT Enable the option OPT"
    ; "--disable", Arg.String (flag Config.Flag.disable), "OPT Disable the option OPT"
    ]
  in
  Arg.parse spec (fun s -> input_file := Some s) usage;
  match !input_file, !output_file with
  | Some input_file, Some output -> (
      Config.set_target `C;
      Targetint.set_num_bits 63;
      (* A hack for the engines of WebAssembly *)
      Config.Flag.disable "loop-reentry";
      Config.Flag.enable "native-backend-type";
      Config.Flag.enable "unbox-refs-in-handlers";
      Config.Flag.enable "native-backtraces";
      (* Small functions are inlined at their calls: LLVM would inline them
         anyway, after the optimizations of the intermediate code *)
      let default name v =
        if not (List.mem ~eq:String.equal name !params_set) then Config.Param.set name v
      in
      default "trivial-function-size" "8";
      (* sequence_cps needs 4 rounds to inline its closures *)
      default "o1-rounds" "4";
      register_primitives ();
      let triple =
        match !target with
        | Some t -> t
        | None -> command_output (!cc ^ " -dumpmachine")
      in
      let arch p = Str.string_match (Str.regexp p) triple 0 in
      let x86 = arch "x86_64" || arch "i[3-6]86" in
      if not x86 then Ll_target.portable := true;
      let target_flags =
        String.concat
          ~sep:" "
          (List.filter_map
             ~f:Fun.id
             [ Option.map !target ~f:(fun t -> "--target=" ^ quote t)
             ; Option.map !sysroot ~f:(fun d -> "--sysroot=" ^ quote d)
             ])
      in
      Ll_target.triple := !target;
      (Ll_target.tls :=
         let linux = Str.string_match (Str.regexp ".*linux") triple 0 in
         if (not !Ll_target.portable) || (x86 && linux)
         then Direct
         else if arch "aarch64" && linux
         then Aarch64_thread_pointer
         else Call);
      if Option.is_some !target || !Ll_target.portable || not (arch "x86_64")
      then Ll_target.datalayout := clang_datalayout !cc target_flags;
      if Str.string_match (Str.regexp ".*-p:32") !Ll_target.datalayout 0
      then (
        Ll_target.word_size := 4;
        Targetint.set_num_bits 31);
      (* With [tailcc], 2 registers hold arguments on i686 *)
      if arch "i[3-6]86" then Ll_target.register_args := 1;
      Ll_target.unwind :=
        (not !Ll_target.portable)
        && arch "x86_64"
        && Ocaml_version.compare Ocaml_version.current [ 5; 5 ] >= 0;
      (Ll_target.stdlib_default :=
         match !target_lib with
         | Some d -> d
         | None -> (
             let config = ocaml_config () in
             match section "standard_library_default" config with
             | Some d -> d
             | None -> Option.value ~default:"" (section "standard_library" config)));
      let ocaml_lib, c_libraries =
        match !target_lib with
        | Some d ->
            d, Option.value ~default:"-lm -lpthread" (makefile_config d "BYTECCLIBS")
        | None ->
            let config = ocaml_config () in
            ( Option.get (section "standard_library" config)
            , Option.value
                ~default:"-lm -lpthread"
                (section "bytecomp_c_libraries" config) )
      in
      try
        let ll, sections = compile ~input_file ~ocaml_lib ~profile:!profile in
        if Filename.check_suffix output ".ll"
        then write_file output ll
        else
          let dir =
            match !keep with
            | Some d ->
                (try Sys.mkdir d 0o755 with Sys_error _ -> ());
                d
            | None ->
                let d = Filename.temp_file "llvm_of_ocaml" "" in
                Sys.remove d;
                Sys.mkdir d 0o700;
                d
          in
          let file f = Filename.concat dir f in
          write_file (file "program.ll") ll;
          List.iter Runtime_files.files ~f:(fun (name, contents) ->
              write_file (file name) contents);
          let portable = !Ll_target.portable in
          let t = Timer.make () in
          run
            (Printf.sprintf
               "%s -passes='default<O%d>' -vectorize-slp=false -S %s -o %s"
               !opt
               !level
               (quote (file "program.ll"))
               (quote (file "program.opt.ll")));
          write_file
            (file "program.tail.ll")
            (mark_tail_calls (read_file (file "program.opt.ll")));
          run
            (Printf.sprintf
               "%s \
                -passes='always-inline,function(sroa,early-cse,instcombine<no-verify-fixpoint>,simplifycfg),rewrite-statepoints-for-gc,function(instcombine<no-verify-fixpoint>,simplifycfg)' \
                %s -o %s"
               !opt
               (quote (file "program.tail.ll"))
               (quote (file "program.bc")));
          if times () then Format.eprintf "  opt: %a@." Timer.print t;
          let t = Timer.make () in
          (* Large programs are split, the parts compiled in parallel *)
          let bitcode = file "program.bc" in
          let parts =
            if !jobs > 1 && (Unix.stat bitcode).Unix.st_size > 1_000_000
            then (
              run
                (Printf.sprintf
                   "%s -j %d -o %s %s"
                   !llvm_split
                   !jobs
                   (quote (file "part"))
                   (quote bitcode));
              List.init ~len:!jobs ~f:(fun i -> file (Printf.sprintf "part%d" i)))
            else [ bitcode ]
          in
          let objects = List.map parts ~f:(fun f -> f ^ ".o") in
          let llc_flags =
            Printf.sprintf
              "-O%d %s -relocation-model=%s"
              !level
              (String.concat
                 ~sep:" "
                 ((match !target with
                    | Some t -> [ "-mtriple=" ^ quote t ]
                    | None -> [])
                 (* The unwind tables of LLVM are wrong where the prologue is
                    not at the start *)
                 @ (if arch "aarch64\\|arm64" then [ "-enable-shrink-wrap=false" ] else [])
                 @
                 (* The arguments of the C functions on the stack are stored
                    in the frame, not pushed after [last_sp] was saved *)
                 if arch "i[3-6]86" && not portable
                 then [ "-no-x86-call-frame-opt" ]
                 else []))
              (if portable then "pic" else "static")
          in
          (* The stack maps, in a section whose bounds the linker gives *)
          let rename o =
            Printf.sprintf
              "%s --rename-section \
               .llvm_stackmaps=camll_stackmaps,alloc,load,%sdata,contents %s"
              objcopy
              (if portable then "" else "readonly,")
              (quote o)
          in
          if !Ll_target.word_size = 8
          then
            run_parallel
              (List.map2 parts objects ~f:(fun f o ->
                   Printf.sprintf
                     "%s %s -filetype=obj %s -o %s && %s"
                     !llc
                     llc_flags
                     (quote f)
                     (quote o)
                     (rename o)))
          else (
            (* The addresses of the functions in the stack maps have 64 bits,
               which the relocations of 32-bit ELF cannot have: they are
               written as two words *)
            run_parallel
              (List.map parts ~f:(fun f ->
                   Printf.sprintf
                     "%s %s -filetype=asm %s -o %s"
                     !llc
                     llc_flags
                     (quote f)
                     (quote (f ^ ".s"))));
            List.iter parts ~f:(fun f ->
                let s =
                  Str.global_replace
                    (Str.regexp
                       "^\\([ \t]*\\)\\.quad[ \t]+\\([A-Za-z_.$][A-Za-z0-9_.$@]*\\)$")
                    "\\1.long \\2\n\\1.long 0"
                    (read_file (f ^ ".s"))
                in
                (* LLVM writes the calls of the statepoints as 64-bit calls,
                   of the same encoding as the 32-bit ones *)
                let s =
                  if arch "i[3-6]86"
                  then
                    Str.global_replace
                      (Str.regexp "^\\([ \t]*\\)callq\\([ \t]\\)")
                      "\\1calll\\2"
                      s
                  else s
                in
                write_file (f ^ ".s") s);
            run_parallel
              (List.map2 parts objects ~f:(fun f o ->
                   Printf.sprintf
                     "%s %s -c %s -o %s && %s"
                     !cc
                     target_flags
                     (quote (f ^ ".s"))
                     (quote o)
                     (rename o))));
          if times () then Format.eprintf "  llc: %a@." Timer.print t;
          let runtime =
            match !runtime_object with
            | Some f -> f
            | None ->
                run
                  (Printf.sprintf
                     "%s %s -O2 -fno-strict-aliasing -fwrapv %s -I%s %s -c %s -o %s"
                     !cc
                     target_flags
                     (if portable then "-DCAMLL_PORTABLE -fPIC" else "")
                     (quote ocaml_lib)
                     (String.concat ~sep:" " (List.rev !ccopts))
                     (quote (file "camll_runtime.c"))
                     (quote (file "camll_runtime.o")));
                file "camll_runtime.o"
          in
          let libs, needed = stub_libraries ~ocaml_lib sections in
          run
            (Printf.sprintf
               "%s %s %s -o %s %s %s -Wl,--start-group %s %s %s -Wl,--end-group %s %s \
                -ldl"
               !cc
               target_flags
               (if portable
                then "-Wl,--wrap=caml_thread_yield,--wrap=caml_thread_initialize"
                else "-no-pie")
               (quote output)
               (String.concat ~sep:" " (List.map objects ~f:quote))
               (quote runtime)
               (String.concat ~sep:" " (List.map libs ~f:quote))
               (String.concat ~sep:" " (List.rev !cclibs))
               (quote (Filename.concat ocaml_lib "libcamlrun.a"))
               (String.concat ~sep:" " needed)
               c_libraries);
          if Option.is_none !keep
          then (
            Array.iter (Sys.readdir dir) ~f:(fun f -> Sys.remove (file f));
            Sys.rmdir dir)
      with Failure msg ->
        prerr_endline msg;
        exit 1)
  | _ ->
      Arg.usage spec usage;
      exit 2
