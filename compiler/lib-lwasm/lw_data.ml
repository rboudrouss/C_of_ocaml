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
open Code
open Lw_wasm

type word =
  | W_int of int32
  | W_addr of int
  | W_val of int
  | W_fun of string
  | W_host of string
  | W_host_fun of string

type t =
  { m : Lw_wasm.t
  ; blocks : int String.Hashtbl.t
  ; mutable static_list : int list
  ; constants : (constant * word) list Int.Hashtbl.t
  ; strings : int String.Hashtbl.t
  }

let create m =
  { m
  ; blocks = String.Hashtbl.create 1024
  ; static_list = []
  ; constants = Int.Hashtbl.create 1024
  ; strings = String.Hashtbl.create 64
  }

let add t w =
  match w with
  | W_int n -> add_word t.m n
  | W_addr off -> add_reloc_word t.m (Reloc_data off) 0l
  | W_val off -> add_reloc_word t.m (Reloc_data off) 4l
  | W_fun f ->
      ignore (elem t.m f);
      add_reloc_word t.m (Reloc_table f) 0l
  | W_host s -> add_reloc_word t.m (Reloc_global (got_mem t.m s)) 0l
  | W_host_fun s -> add_reloc_word t.m (Reloc_global (got_func t.m s)) 0l

let words t l =
  align_data t.m 4;
  let off = data_offset t.m in
  List.iter l ~f:(add t);
  off

let key l =
  String.concat
    ~sep:","
    (List.map l ~f:(fun w ->
         match w with
         | W_int n -> Int32.to_string n
         | W_addr o -> "a" ^ string_of_int o
         | W_val o -> "v" ^ string_of_int o
         | W_fun f -> "f" ^ f
         | W_host s -> "h" ^ s
         | W_host_fun s -> "g" ^ s))

let block t ~tag fields =
  let l =
    W_int (Lw_rt.header ~wosize:(List.length fields) ~tag ~color:Lw_rt.static_color)
    :: fields
  in
  let k = key l in
  match String.Hashtbl.find_opt t.blocks k with
  | Some off -> off
  | None ->
      let off = words t l in
      String.Hashtbl.add t.blocks k off;
      t.static_list <- off :: t.static_list;
      off

let word_size = 4

let words_of_bytes s =
  let len = String.length s in
  let wosize = (len / word_size) + 1 in
  let bytes = Bytes.make (wosize * word_size) '\000' in
  Bytes.blit_string ~src:s ~src_pos:0 ~dst:bytes ~dst_pos:0 ~len;
  Bytes.set bytes ((wosize * word_size) - 1) (Char.chr ((wosize * word_size) - 1 - len));
  List.init ~len:wosize ~f:(fun i -> W_int (Bytes.get_int32_le bytes (i * word_size)))

let int64_words i =
  [ W_int (Int64.to_int32 i); W_int (Int64.to_int32 (Int64.shift_right_logical i 32)) ]

let rec constant t c =
  match c with
  | Int i ->
      W_int (Int64.to_int32 (Int64.add (Int64.shift_left (Targetint.to_int64 i) 1) 1L))
  | _ -> (
      let h = Hashtbl.hash c in
      let l = Int.Hashtbl.find_opt t.constants h |> Option.value ~default:[] in
      match List.find_opt l ~f:(fun (c', _) -> Constant.equal c c') with
      | Some (_, w) -> w
      | None ->
          let w = W_val (block_constant t c) in
          Int.Hashtbl.replace t.constants h ((c, w) :: l);
          w)

and block_constant t c =
  match c with
  | Int _ -> assert false
  | String s | NativeString (Byte s) | NativeString (Utf (Utf8 s)) ->
      block t ~tag:Obj.string_tag (words_of_bytes s)
  | Float f -> block t ~tag:Obj.double_tag (int64_words f)
  | Float_array (a, _) ->
      block t ~tag:Obj.double_array_tag (List.concat_map (Array.to_list a) ~f:int64_words)
  | Int64 i -> block t ~tag:Obj.custom_tag (W_host "caml_int64_ops" :: int64_words i)
  | Int32 i -> block t ~tag:Obj.custom_tag [ W_host "caml_int32_ops"; W_int i ]
  | NativeInt i ->
      block
        t
        ~tag:Obj.custom_tag
        [ W_host "caml_nativeint_ops"; W_int (Int64.to_int32 i) ]
  | Tuple (tag, a, _, _) ->
      block t ~tag (Array.to_list (Array.map a ~f:(fun c -> constant t c)))
  | Float32 _ -> failwith "c_of_ocaml: float32 constants are not supported"
  | Null_ -> failwith "c_of_ocaml: null constants are not supported"

let address off = [ Global_get memory_base; I32_const (Int32.of_int off); i32_add ]

let word_code t w =
  match w with
  | W_int n -> [ I32_const n ]
  | W_addr off -> address off
  | W_val off -> address (off + 4)
  | W_fun f ->
      let i = elem t.m f in
      [ Global_get table_base; I32_const (Int32.of_int i); i32_add ]
  | W_host s -> [ Global_get (got_mem t.m s) ]
  | W_host_fun s -> [ Global_get (got_func t.m s) ]

let c_string t s =
  match String.Hashtbl.find_opt t.strings s with
  | Some off -> off
  | None ->
      let off = data_offset t.m in
      Buffer.add_string t.m.data s;
      Buffer.add_char t.m.data '\000';
      String.Hashtbl.add t.strings s off;
      off

let table t l = words t (l @ [ W_int 0l ])
