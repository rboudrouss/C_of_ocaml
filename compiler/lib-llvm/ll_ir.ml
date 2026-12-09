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


(* The text of LLVM IR: types, the representations of the values, and a
   builder of the body of a function *)

open! Stdlib

(* The representation of a variable: OCaml values (pointers of address
   space 1, which the GC scans and moves), integers known to be integers
   (tagged, never scanned), or unboxed numbers *)
type repr =
  | Val
  | Tag
  | Dbl
  | I64
  | I32
  | Nat

let repr_equal (a : repr) b = Poly.equal a b

(* The integers of the size of a word *)
let iw = "iW"

let word_size () = !Ll_target.word_size

let lltype r =
  match r with
  | Val -> "ptr addrspace(1)"
  | Tag | Nat -> iw
  | I64 -> "i64"
  | Dbl -> "double"
  | I32 -> "i32"

let vt = "ptr addrspace(1)"

(* A word as an LLVM constant, wrapped to the size of a word *)
let word_literal i =
  if word_size () = 8 then Int64.to_string i else Int32.to_string (Int64.to_int32 i)

(* A tagged integer as an LLVM constant of type [vt] *)
let val_of_int64 i = Printf.sprintf "inttoptr (iW %s to ptr addrspace(1))" (word_literal i)

let tagged i = Int64.add (Int64.shift_left i 1) 1L

let val_unit = val_of_int64 1L

let val_false = val_unit

let val_true = val_of_int64 3L

let llstring s =
  let b = Buffer.create (String.length s + 3) in
  Buffer.add_string b "c\"";
  String.iter s ~f:(fun c ->
      match c with
      | ' ' .. '~' when not (Char.equal c '"' || Char.equal c '\\' || Char.equal c 'W') ->
          (* (W escaped: [iW] is replaced in the text) *)
          Buffer.add_char b c
      | _ -> Printf.bprintf b "\\%02X" (Char.code c));
  Buffer.add_char b '"';
  Buffer.contents b

let sanitize s =
  String.map s ~f:(fun c ->
      match c with
      | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '_' | '.' -> c
      | _ -> '_')

let double_bits f = Printf.sprintf "0x%016LX" f

(* A function body under construction: its LLVM blocks, each with its phi
   nodes (added as the edges reaching it are emitted) and its
   instructions *)
type block =
  { label : string
  ; phis : Buffer.t
  ; body : Buffer.t
  }

type builder =
  { mutable blocks : block list  (** In reverse order *)
  ; mutable cur : block
  ; mutable count : int
  ; block_table : block String.Hashtbl.t
  ; allocas : Buffer.t  (** At the start of the entry block *)
  }

let new_block label = { label; phis = Buffer.create 64; body = Buffer.create 256 }

let create () =
  let b = new_block "entry" in
  let t = String.Hashtbl.create 64 in
  String.Hashtbl.add t "entry" b;
  { blocks = [ b ]; cur = b; count = 0; block_table = t; allocas = Buffer.create 64 }

let fresh b =
  b.count <- b.count + 1;
  Printf.sprintf "%%t%d" b.count

let fresh_label b prefix =
  b.count <- b.count + 1;
  Printf.sprintf "%s%d" prefix b.count

(* The block of label [l], created if needed (not current) *)
let block b l =
  match String.Hashtbl.find_opt b.block_table l with
  | Some blk -> blk
  | None ->
      let blk = new_block l in
      String.Hashtbl.add b.block_table l blk;
      b.blocks <- blk :: b.blocks;
      blk

(* Instructions are added to the current block *)
let switch_to b l = b.cur <- block b l

let current_label b = b.cur.label

let emit b s =
  Buffer.add_string b.cur.body "  ";
  Buffer.add_string b.cur.body s;
  Buffer.add_char b.cur.body '\n'

let emitf b fmt = Printf.ksprintf (emit b) fmt

(* An instruction with a result: its name *)
let ins b fmt =
  Printf.ksprintf
    (fun s ->
      let r = fresh b in
      emit b (r ^ " = " ^ s);
      r)
    fmt

let add_phi b l s =
  let blk = block b l in
  Buffer.add_string blk.phis "  ";
  Buffer.add_string blk.phis s;
  Buffer.add_char blk.phis '\n'

(* A static alloca, in the entry block *)
let alloca b ty =
  b.count <- b.count + 1;
  let r = Printf.sprintf "%%t%d" b.count in
  Printf.bprintf b.allocas "  %s = alloca %s\n" r ty;
  r

let output b buf =
  List.iter (List.rev b.blocks) ~f:(fun blk ->
      Buffer.add_string buf blk.label;
      Buffer.add_string buf ":\n";
      if String.equal blk.label "entry" then Buffer.add_buffer buf b.allocas;
      Buffer.add_buffer buf blk.phis;
      Buffer.add_buffer buf blk.body)

(* Common instructions *)

let to_int b v = ins b "ptrtoint ptr addrspace(1) %s to iW" v

let of_int b i = ins b "inttoptr iW %s to ptr addrspace(1)" i

(* The address of field [i] of [v] *)
let field_addr b v i =
  if i = 0 then v else ins b "getelementptr inbounds i8, ptr addrspace(1) %s, iW %d" v (word_size () * i)

(* The address of the double [i] of the float block [v] *)
let double_field_addr b v i =
  if i = 0 then v else ins b "getelementptr inbounds double, ptr addrspace(1) %s, iW %d" v i

let load_field b v i = ins b "load ptr addrspace(1), ptr addrspace(1) %s" (field_addr b v i)

let store_field b v i x =
  emitf b "store ptr addrspace(1) %s, ptr addrspace(1) %s" x (field_addr b v i)

(* The header of a block *)
(* Type-based alias analysis: the headers of the blocks (written by the
   allocations only) and the structures of the bigarrays (written by the
   runtime only) are never written by the stores of the code *)
let tbaa_header = "!tbaa !4"

let tbaa_bigarray = "!tbaa !6, !invariant.load !8"

let header b v =
  ins
    b
    "load iW, ptr addrspace(1) %s, %s"
    (ins b "getelementptr i8, ptr addrspace(1) %s, iW -%d" v (word_size ()))
    tbaa_header

(* The size of a block never changes (unlike its color, or the tag of a lazy
   value): its load can be moved out of the loops *)
let wosize b v =
  let h =
    ins
      b
      "load iW, ptr addrspace(1) %s, %s, !invariant.load !8"
      (ins b "getelementptr i8, ptr addrspace(1) %s, iW -%d" v (word_size ()))
      tbaa_header
  in
  ins b "lshr iW %s, 10" h

let tag b v = ins b "and iW %s, 255" (header b v)

(* The number of elements of a float array: its size in words on 64-bit
   platforms *)
let float_array_length b v =
  if word_size () = 8 then wosize b v else ins b "lshr iW %s, 1" (wosize b v)

(* Of an array, which may be a float array *)
let array_length b v =
  if word_size () = 8
  then wosize b v
  else
    ins
      b
      "select i1 %s, iW %s, iW %s"
      (ins b "icmp eq iW %s, %d" (tag b v) Obj.double_array_tag)
      (float_array_length b v)
      (wosize b v)

(* Tagging *)
let untag b i = ins b "ashr iW %s, 1" i

let tag_int b i = ins b "or iW %s, 1" (ins b "shl iW %s, 1" i)

let bool_of_i1 b c = ins b "select i1 %s, iW 3, iW 1" c

let i1_of_bool b i = ins b "icmp ne iW %s, 1" i

(* The calling convention of the OCaml functions (tailcc): the first
   [max_reg_args] arguments, then the closure, in registers; the others in
   [camll_args], a thread-local array, which the callee reads on entry. No
   argument goes on the stack, so that a tail call never moves the return
   address of the frame it replaces (see the runtime). *)
let max_reg_args () = !Ll_target.register_args

let max_extra_args = 256

(* The address of the thread-local variable [name] of the runtime *)
let tls b name = ins b "call ptr @camll_tls.%s()" name

let extra_arg_addr b i =
  ins b "getelementptr inbounds [%d x i64], ptr %s, i64 0, i64 %d" max_extra_args (tls b "camll_args") i

(* The arguments in registers and the others: the first ones, of the size
   of a word on 32-bit platforms (the others would go on the stack) *)
let split_args l =
  let max = max_reg_args () in
  let rec split n l =
    match l with
    | [] -> [], []
    | ((t, _) as x) :: r ->
        if n < max && (word_size () = 8 || String.equal t vt || String.equal t iw)
        then
          let regs, extra = split (n + 1) r in
          x :: regs, extra
        else
          let regs, extra = split n r in
          regs, x :: extra
  in
  split 0 l

(* The arguments of a call, [(type, value)] pairs, then the closure: the
   extra arguments are stored, the others returned as the text of the
   arguments *)
let pass_args b args closure =
  let regs, extra = split_args args in
  if List.length extra > max_extra_args then failwith "llvm_of_ocaml: too many arguments";
  List.iteri extra ~f:(fun i (t, v) -> emitf b "store volatile %s %s, ptr %s" t v (extra_arg_addr b i));
  String.concat ~sep:", " (List.map (regs @ [ closure ]) ~f:(fun (t, v) -> t ^ " " ^ v))

(* The parameters of a function: [(type, name)] pairs, then the closure. The
   extra ones are loaded (the builder being at the entry), the others
   returned as the text of the parameters *)
let receive_params b params closure =
  let regs, extra = split_args params in
  List.iteri extra ~f:(fun i (t, v) -> emitf b "%s = load volatile %s, ptr %s" v t (extra_arg_addr b i));
  String.concat ~sep:", " (List.map (regs @ [ closure ]) ~f:(fun (t, v) -> t ^ " " ^ v))
