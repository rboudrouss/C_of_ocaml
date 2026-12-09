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


(* The values of a function: its variables, their representations, the
   allocations, the exceptions, the edges between blocks *)

open! Stdlib
open Code
open! Ll_ir
open! Ll_ctx

(* The attributes of a call: no statepoint (a call which cannot trigger a
   GC, or a tail call) *)
let leaf = "#1"

let unlikely = "!prof !0"

let likely = "!prof !1"

(* Before a call of C code which may trigger a GC or call back OCaml code:
   where the frames of the generated code start (see the runtime) *)
let record_sp ctx =
  let sp = ins ctx.b "call ptr @llvm.stacksave.p0()" in
  emitf ctx.b "store ptr %s, ptr %s" sp (ins ctx.b "load ptr, ptr %s" (tls ctx.b "camll_running"))

let unbound x = failwith (Format.asprintf "llvm_of_ocaml: unbound variable %a" Var.print x)

(* A variable, in its representation *)
let var ctx x =
  if Var.equal x ctx.env_var
  then "%env"
  else
    match location ctx x with
    | Some Local -> (
        match Var.Hashtbl.find_opt ctx.assigned x with
        | Some a -> ins ctx.b "load %s, ptr %s" (lltype (var_repr ctx x)) a
        | None -> (
            match Var.Hashtbl.find_opt ctx.values x with
            | Some v -> v
            | None -> unbound x))
    | Some (Env i) -> load_field ctx.b "%env" i
    | Some (Sibling d) -> field_addr ctx.b "%env" d
    | Some (Global g) -> ins ctx.b "load ptr addrspace(1), ptr @%s" g
    | Some (Static e) -> e
    | None -> unbound x

(* Allocation of a block of [wosize] fields, initialized by the caller
   with plain stores (small blocks) or [caml_initialize] *)
let alloc ctx ~wosize ~tag =
  let hd = Int64.(logor (shift_left (of_int wosize) 10) (of_int tag)) in
  if wosize <= 256
  then ins ctx.b "call ptr addrspace(1) @camll_alloc_fn(iW %d, iW %s)" wosize (word_literal hd)
  else (
    record_sp ctx;
    ins ctx.b "call ptr addrspace(1) @camll_alloc_shr(iW %d, iW %d)" wosize tag)

let init_field ctx ~wosize v i x =
  if wosize <= 256
  then store_field ctx.b v i x
  else emitf ctx.b "call void @caml_initialize(ptr addrspace(1) %s, ptr addrspace(1) %s) %s" (field_addr ctx.b v i) x leaf

(* The size of a double, of an integer of 64 bits, in words *)
let double_wosize () = 8 / word_size ()

let box_double ctx d =
  let v = alloc ctx ~wosize:(double_wosize ()) ~tag:Obj.double_tag in
  emitf ctx.b "store double %s, ptr addrspace(1) %s" d v;
  v

let custom_ops r =
  match r with
  | I64 -> "@caml_int64_ops"
  | I32 -> "@caml_int32_ops"
  | Nat -> "@caml_nativeint_ops"
  | Val | Tag | Dbl -> assert false

let box_custom ctx r i =
  let wosize =
    match r with
    | I64 -> 1 + double_wosize ()
    | _ -> 2
  in
  let v = alloc ctx ~wosize ~tag:Obj.custom_tag in
  emitf ctx.b "store ptr %s, ptr addrspace(1) %s" (custom_ops r) v;
  emitf ctx.b "store %s %s, ptr addrspace(1) %s" (lltype r) i (field_addr ctx.b v 1);
  v

let zero r =
  match r with
  | Val -> val_unit
  | Tag -> "1"
  | Dbl -> "0.0"
  | I64 | I32 | Nat -> "0"

(* Convert [v] from the representation [from] to [into] *)
let rec convert ctx ~from ~into v =
  if repr_equal from into
  then v
  else
    match from, into with
    | Val, Tag -> to_int ctx.b v
    | Tag, Val -> of_int ctx.b v
    | Val, Dbl -> ins ctx.b "load double, ptr addrspace(1) %s" v
    | Val, (I64 | I32 | Nat) -> ins ctx.b "load %s, ptr addrspace(1) %s" (lltype into) (field_addr ctx.b v 1)
    | Dbl, Val -> box_double ctx v
    | (I64 | I32 | Nat), Val -> box_custom ctx from v
    | Tag, (Dbl | I64 | I32 | Nat) ->
        (* An integer where a number is expected: in dead code, or the
           sentinel of the dead code elimination *)
        zero into
    | (Dbl | I64 | I32 | Nat), _ -> convert ctx ~from:Val ~into (convert ctx ~from ~into:Val v)
    | Val, Val | Tag, Tag -> assert false

(* The variable [x] in the representation [r] *)
let as_repr ctx r x =
  match r, Typing.var_type ctx.p.types x with
  | (Dbl | I64 | I32 | Nat), Int _ when not (Var.equal x ctx.env_var) ->
      (* An integer where a number is expected: in dead code, or the sentinel
         the dead code elimination puts in place of the dead fields of a
         float block and of the dead arguments and return values *)
      zero r
  | _ -> convert ctx ~from:(var_repr ctx x) ~into:r (var ctx x)

let as_val ctx x = as_repr ctx Val x

let as_int ctx x = as_repr ctx Tag x

(* Define [x] as [v], of representation [r] *)
let define ctx x r v =
  match location ctx x with
  | Some (Global g) ->
      emitf ctx.b "store ptr addrspace(1) %s, ptr @%s" (convert ctx ~from:r ~into:Val v) g
  | _ -> (
      let own = var_repr ctx x in
      let v = convert ctx ~from:r ~into:own v in
      match Var.Hashtbl.find_opt ctx.assigned x with
      | Some a -> emitf ctx.b "store %s %s, ptr %s" (lltype own) v a
      | None -> Var.Hashtbl.replace ctx.values x v)

let local_name x = Printf.sprintf "%%v%d" (Var.idx x)

(* The parameter of the block [pc] its branch tests, if some edges give it
   a block allocated: the test is made on each edge, where it is known on
   those *)
let tested_param ctx pc =
  let block = Addr.Map.find pc ctx.p.blocks in
  match block.branch with
  | Cond (x, _, _) when BitSet.mem ctx.p.tested pc && not (Var.Hashtbl.mem ctx.assigned x)
    -> (
      match var_repr ctx x with
      | Val | Tag -> Some x
      | Dbl | I64 | I32 | Nat -> None)
  | _ -> None

let test_name x = Printf.sprintf "%%c%d" (Var.idx x)

(* The LLVM block to branch to for the continuation [(pc, args)]: an edge
   block passing the arguments to the phi nodes of the block, if it has
   parameters *)
let edge ctx (pc, args) =
  let params = (Addr.Map.find pc ctx.p.blocks).params in
  if List.is_empty params
  then block_label pc
  else (
    let saved = current_label ctx.b in
    let e = fresh_label ctx.b "E" in
    switch_to ctx.b e;
    let values =
      List.map2 params args ~f:(fun p a ->
          let r = var_repr ctx p in
          p, r, as_repr ctx r a)
    in
    let test =
      Option.map (tested_param ctx pc) ~f:(fun x ->
          ( x
          , List.find_map (List.combine values args) ~f:(fun ((p, r, v), a) ->
                if not (Var.equal p x)
                then None
                else if BitSet.mem ctx.p.allocated (Var.idx a)
                then Some "true"
                else
                  Some
                    (i1_of_bool
                       ctx.b
                       (match r with
                       | Tag -> v
                       | _ -> convert ctx ~from:r ~into:Tag v)))
            |> Option.get ))
    in
    let pred = current_label ctx.b in
    List.iter values ~f:(fun (p, r, v) ->
        add_incoming (phi ctx (block_label pc) ~result:(local_name p) ~ty:(lltype r)) v pred);
    Option.iter test ~f:(fun (x, c) ->
        add_incoming (phi ctx (block_label pc) ~result:(test_name x) ~ty:"i1") c pred);
    emitf ctx.b "br label %%%s" (block_label pc);
    switch_to ctx.b saved;
    e)

let branch ctx cont = emitf ctx.b "br label %%%s" (edge ctx cont)

(* Exceptions *)

let return_value ctx r v =
  if not (repr_equal r ctx.ret)
  then failwith "llvm_of_ocaml: a function returning an unboxed number returns a value";
  emitf ctx.b "ret %s %s" (lltype r) v

(* Raise the exception [exn] (a value) *)
let raise_exn ctx traps exn =
  if List.is_empty traps then ctx.raises_self <- true;
  match traps with
  | [] ->
      if repr_equal ctx.ret Val
      then
        (* An exception result, derived from the exception for LLVM *)
        return_value ctx Val (ins ctx.b "getelementptr i8, ptr addrspace(1) %s, iW 2" exn)
      else (
        emitf ctx.b "call void @camll_fatal_uncaught(ptr addrspace(1) %s)" exn;
        emit ctx.b "unreachable")
  | { exn_var; handler } :: _ ->
      add_incoming
        (phi ctx handler ~result:(local_name exn_var) ~ty:vt)
        exn
        (current_label ctx.b);
      emitf ctx.b "br label %%%s" handler

(* Backtraces: an exception is raised, or goes through a call, at the last
   debug event *)
let fun_name ctx =
  match ctx.fn with
  | Some f -> Var.get_name f
  | None -> None

let call_position ctx =
  match ctx.call_position with
  | Some pi as p when Parse_bytecode.Debug.is_after pi -> p
  | _ -> ctx.position

(* The location of a call, which may trigger a GC, in its record of the
   stack maps, for [Printexc.get_callstack]: LLVM puts the locations of the
   calls inlined after it *)
let call_site ctx =
  match call_position ctx with
  | Some pi when ctx.p.debug_info ->
      Printf.sprintf
        " [ \"deopt\"(i32 %d) ]"
        (Ll_data.location_id ctx.p.out pi ~fun_name:(fun_name ctx))
  | _ -> ""

let backtrace ctx kind =
  let position =
    match kind with
    | `Call -> call_position ctx
    | `Raise _ -> ctx.position
  in
  match position with
  | Some pi when ctx.p.debug_info -> (
      let fun_name = fun_name ctx in
      match kind with
      | `Call ->
          let l = Ll_data.location ctx.p.out pi ~fun_name ~is_raise:false in
          emitf ctx.b "call void @camll_bt_call(ptr @%s) %s" l leaf
      | `Raise (exn, reraise) ->
          (* The implicit re-raises of the handlers have no location *)
          let l =
            if reraise
            then "null"
            else "@" ^ Ll_data.location ctx.p.out pi ~fun_name ~is_raise:true
          in
          emitf
            ctx.b
            "call void @camll_bt_raise(ptr addrspace(1) %s, ptr %s, i32 %d) %s"
            exn
            l
            (if reraise then 1 else 0)
            leaf)
  | Some _ | None -> ()

(* Check whether [r] is an exception result, and raise it then *)
let check_exn ?(tail = false) ctx traps r =
  if List.is_empty traps then ctx.raises_self <- true;
  let ri = to_int ctx.b r in
  let c = ins ctx.b "icmp eq iW %s, 2" (ins ctx.b "and iW %s, 3" ri) in
  let x = fresh_label ctx.b "X" in
  let n = fresh_label ctx.b "N" in
  emitf ctx.b "br i1 %s, label %%%s, label %%%s, %s" c x n unlikely;
  switch_to ctx.b x;
  (* The frame of a tail call is not in the backtraces *)
  if not tail then backtrace ctx `Call;
  (match traps with
  | [] when repr_equal ctx.ret Val -> return_value ctx Val r
  | _ -> raise_exn ctx traps (ins ctx.b "getelementptr i8, ptr addrspace(1) %s, iW -2" r));
  switch_to ctx.b n
