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


(* The output of the program-wide definitions: the static data (constants,
   closed closures), the globals, the declarations of the external
   functions *)

open! Stdlib
open Code
open! Ll_ir

type output =
  { data : Buffer.t  (** Definitions of the static data and of the globals *)
  ; static_names : string String.Hashtbl.t  (** Static data by contents *)
  ; constants : (constant * string) list Int.Hashtbl.t
        (** The expression (of type [vt]) of each constant emitted *)
  ; decls : string String.Hashtbl.t  (** External functions declared *)
  ; locations : string String.Hashtbl.t  (** Locations of backtraces, by contents *)
  ; location_ids : int String.Hashtbl.t  (** Indices in [camll_locations] *)
  ; mutable location_list : string list  (** Reversed *)
  ; mutable count : int
  }

let create () =
  { data = Buffer.create 65536
  ; static_names = String.Hashtbl.create 1024
  ; constants = Int.Hashtbl.create 1024
  ; decls = String.Hashtbl.create 256
  ; locations = String.Hashtbl.create 256
  ; location_ids = String.Hashtbl.create 256
  ; location_list = []
  ; count = 0
  }

let declare out name decl =
  if not (String.Hashtbl.mem out.decls name) then String.Hashtbl.add out.decls name decl

(* A C function returning a value and taking values *)
let declare_c out name n =
  declare
    out
    name
    (Printf.sprintf
       "declare ptr addrspace(1) @%s(%s)"
       name
       (String.concat ~sep:", " (List.init ~len:n ~f:(fun _ -> vt))))

let header ~wosize ~tag =
  (* Static data: never marked by the GC (NOT_MARKABLE) *)
  Int64.(logor (shift_left (of_int wosize) 10) (of_int ((3 lsl 8) lor tag)))

(* The address (in address space 0) of the first field of the static block
   [name] *)
let static_address name =
  Printf.sprintf "getelementptr inbounds (i8, ptr @%s, iW %d)" name (word_size ())

(* As an OCaml value *)
let static_value name =
  Printf.sprintf "addrspacecast (ptr %s to ptr addrspace(1))" (static_address name)

(* A field of static data: its type and its initializer *)
type field =
  | Word of int64
  | Pointer of string  (** An address in address space 0 *)
  | Double of int64
  | Int64 of int64

let field_text f =
  match f with
  | Word i -> "iW", "iW " ^ word_literal i
  | Pointer p -> "ptr", Printf.sprintf "ptr %s" p
  | Double d -> "double", Printf.sprintf "double %s" (double_bits d)
  | Int64 i -> "i64", Printf.sprintf "i64 %Ld" i

(* Its size in words *)
let field_words f =
  match f with
  | Word _ | Pointer _ -> 1
  | Double _ | Int64 _ -> 8 / word_size ()

(* A block of static data, shared with any block of the same contents;
   [constant] if it is never written *)
let static_block out ~constant ~tag fields =
  let wosize = List.fold_left fields ~init:0 ~f:(fun n f -> n + field_words f) in
  let fields = Word (header ~wosize ~tag) :: fields in
  let texts = List.map fields ~f:field_text in
  let ty = "<{ " ^ String.concat ~sep:", " (List.map texts ~f:fst) ^ " }>" in
  let init = "<{ " ^ String.concat ~sep:", " (List.map texts ~f:snd) ^ " }>" in
  let key = (if constant then "c" else "g") ^ ty ^ init in
  match String.Hashtbl.find_opt out.static_names key with
  | Some name -> name
  | None ->
      out.count <- out.count + 1;
      let name = Printf.sprintf "camll_k%d" out.count in
      String.Hashtbl.add out.static_names key name;
      Printf.bprintf
        out.data
        "@%s = internal %s %s %s, align 8\n"
        name
        (if constant then "constant" else "global")
        ty
        init;
      name

let words_of_bytes s =
  (* Little-endian words of the string [s] followed by the padding of
     OCaml strings *)
  let len = String.length s in
  let ws = word_size () in
  let wosize = (len / ws) + 1 in
  let bytes = Bytes.make (wosize * ws) '\000' in
  Bytes.blit_string ~src:s ~src_pos:0 ~dst:bytes ~dst_pos:0 ~len;
  Bytes.set bytes ((wosize * ws) - 1) (Char.chr ((wosize * ws) - 1 - len));
  List.init ~len:wosize ~f:(fun i ->
      let w = ref 0L in
      for j = ws - 1 downto 0 do
        w :=
          Int64.logor
            (Int64.shift_left !w 8)
            (Int64.of_int (Char.code (Bytes.get bytes ((i * ws) + j))))
      done;
      Word !w)

let rec constant_field out c =
  match c with
  | Int i -> Word (tagged (Targetint.to_int64 i))
  | _ -> Pointer (static_address (constant_name out c))

(* The static block of a constant *)
and constant_name out c =
  let h = Hashtbl.hash c in
  let l = Int.Hashtbl.find_opt out.constants h |> Option.value ~default:[] in
  match List.find_opt l ~f:(fun (c', _) -> Constant.equal c c') with
  | Some (_, n) -> n
  | None ->
      let n = block_constant out c in
      Int.Hashtbl.replace out.constants h ((c, n) :: l);
      n

and block_constant out c =
  match c with
  | Int _ -> assert false
  | String s | NativeString (Byte s) | NativeString (Utf (Utf8 s)) ->
      (* Strings may be mutated with [Bytes.unsafe_of_string] *)
      static_block out ~constant:false ~tag:Obj.string_tag (words_of_bytes s)
  | Float f -> static_block out ~constant:true ~tag:Obj.double_tag [ Double f ]
  | Float_array (a, _) ->
      static_block
        out
        ~constant:false
        ~tag:Obj.double_array_tag
        (List.map (Array.to_list a) ~f:(fun f -> Double f))
  | Int64 i ->
      static_block
        out
        ~constant:true
        ~tag:Obj.custom_tag
        [ Pointer "@caml_int64_ops"; Int64 i ]
  | Int32 i ->
      static_block
        out
        ~constant:true
        ~tag:Obj.custom_tag
        [ Pointer "@caml_int32_ops"; Word (Int64.of_int32 i) ]
  | NativeInt i ->
      static_block
        out
        ~constant:true
        ~tag:Obj.custom_tag
        [ Pointer "@caml_nativeint_ops"; Word i ]
  | Tuple (tag, a, kind, _) ->
      let fields = Array.to_list (Array.map a ~f:(fun c -> constant_field out c)) in
      static_block
        out
        ~constant:
          (match kind with
          | NotArray -> true
          | Array | Unknown -> false)
        ~tag
        fields
  | Float32 _ -> failwith "llvm_of_ocaml: float32 constants are not supported"
  | Null_ -> failwith "llvm_of_ocaml: null constants are not supported"

(* A constant as an OCaml value (an LLVM constant of type [vt]) *)
let constant_value out c =
  match c with
  | Int i -> val_of_int64 (tagged (Targetint.to_int64 i))
  | _ -> static_value (constant_name out c)

(* A constant in the representation [r] *)
let constant_repr out c r =
  match r, c with
  | Val, _ -> constant_value out c
  | Tag, Int i -> word_literal (tagged (Targetint.to_int64 i))
  | Dbl, Float f -> double_bits f
  | I64, Int64 i -> Printf.sprintf "%Ld" i
  | I32, Int32 i -> Printf.sprintf "%ld" i
  | Nat, NativeInt i -> word_literal i
  | (Tag | Dbl | I64 | I32 | Nat), _ -> (
      (* Dead code *)
      match r with
      | Dbl -> "0.0"
      | _ -> "0")

(* The location of a raise or of a call, for the backtraces: a [struct
   camll_location] of the runtime *)
let rec location out (pi : Parse_info.t) ~fun_name ~is_raise =
  match Parse_bytecode.Debug.event_chain pi with
  | pi :: (_ :: _ as call_sites) ->
      let next = location_chain out call_sites ~fun_name in
      event_location out pi ~fun_name ~is_raise ~next
  | _ -> event_location out pi ~fun_name ~is_raise ~next:None

and location_chain out l ~fun_name =
  match l with
  | [] -> None
  | pi :: r ->
      let next = location_chain out r ~fun_name in
      Some (event_location out pi ~fun_name ~is_raise:false ~next)

and event_location out (pi : Parse_info.t) ~fun_name ~is_raise ~next =
  let file =
    match pi.name, pi.src with
    | Some n, _ | None, Some n -> n
    | None, None -> "_none_"
  in
  (* As the bytecode runtime: the enclosing definition and the location of
     the debug event *)
  let defname, start_lnum, end_lnum, start_chr, end_chr, end_offset =
    match Parse_bytecode.Debug.event pi with
    | Some (defname, s, e) ->
        ( defname
        , s.pos_lnum
        , e.pos_lnum
        , s.pos_cnum - s.pos_bol
        , e.pos_cnum - e.pos_bol
        , e.pos_cnum - s.pos_bol )
    | None ->
        let m =
          String.capitalize_ascii (Filename.remove_extension (Filename.basename file))
        in
        ( (match fun_name with
          | Some f -> m ^ "." ^ f
          | None -> m)
        , pi.line
        , pi.line
        , pi.col
        , pi.col
        , pi.col )
  in
  let key =
    Printf.sprintf
      "%s\000%s\000%d\000%d\000%d\000%d\000%d\000%b\000%s"
      file
      defname
      start_lnum
      end_lnum
      start_chr
      end_chr
      end_offset
      is_raise
      (Option.value ~default:"" next)
  in
  match String.Hashtbl.find_opt out.locations key with
  | Some name -> name
  | None ->
      out.count <- out.count + 1;
      let name = Printf.sprintf "camll_l%d" out.count in
      let str s =
        out.count <- out.count + 1;
        let n = Printf.sprintf "camll_s%d" out.count in
        Printf.bprintf
          out.data
          "@%s = private unnamed_addr constant [%d x i8] %s\n"
          n
          (String.length s + 1)
          (llstring (s ^ "\000"));
        n
      in
      let f = str file and d = str defname in
      Printf.bprintf
        out.data
        "@%s = internal constant { ptr, ptr, i32, i32, i32, i32, i32, i32, ptr } { ptr @%s, \
         ptr @%s, i32 %d, i32 %d, i32 %d, i32 %d, i32 %d, i32 %d, ptr %s }\n"
        name
        f
        d
        start_lnum
        end_lnum
        start_chr
        end_chr
        end_offset
        (if is_raise then 1 else 0)
        (match next with
        | Some n -> "@" ^ n
        | None -> "null");
      String.Hashtbl.add out.locations key name;
      name

(* The index of a location in the table [camll_locations], the location of
   a call in the stack maps (see [Ll_value.call_site]) *)
let location_id out pi ~fun_name =
  let name = location out pi ~fun_name ~is_raise:false in
  match String.Hashtbl.find_opt out.location_ids name with
  | Some i -> i
  | None ->
      let i = String.Hashtbl.length out.location_ids in
      String.Hashtbl.add out.location_ids name i;
      out.location_list <- name :: out.location_list;
      i

let locations_table out =
  let l = List.rev out.location_list in
  Printf.sprintf
    "@camll_locations = constant [%d x ptr] [%s]\n"
    (List.length l)
    (String.concat ~sep:", " (List.map l ~f:(fun n -> "ptr @" ^ n)))
