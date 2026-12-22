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

(* The offsets must match camlc.h and OCaml 5 as clang lays them out on wasm32 *)

open! Stdlib
open Lw_wasm
open! C_repr

type locals =
  { mutable next : int
  ; mutable types : valtype list
  }

type env =
  { m : Lw_wasm.t
  ; locals : locals
  }

let fresh env t =
  let n = env.locals.next in
  env.locals.next <- n + 1;
  env.locals.types <- t :: env.locals.types;
  n

let wasm_type r =
  match r with
  | Value | Unboxed_int32 | Unboxed_nativeint -> I32
  | Double -> F64
  | Unboxed_int64 -> I64

let i32 n = I32_const (Int32.of_int n)

let val_int n = I32_const (Int32.of_int ((n lsl 1) lor 1))

let val_unit = val_int 0

let val_false = val_unit

let tagged_int (i : Targetint.t) =
  I32_const (Int64.to_int32 (Int64.add (Int64.shift_left (Targetint.to_int64 i) 1) 1L))

let field e i = e @ [ Load (I32_load, 4 * i) ]

let long_val e = e @ [ i32 1; i32_shr_s ]

let val_long e = e @ [ i32 1; i32_shl; i32 1; i32_or ]

let val_bool cond = cond @ [ i32 1; i32_shl; i32 1; i32_or ]

let is_long e = e @ [ i32 1; i32_and ]

let is_exception_result e = e @ [ i32 3; i32_and; i32 2; i32_eq ]

let extract_exception e = e @ [ I32_const (-4l); i32_and ]

let make_exception_result e = e @ [ i32 2; i32_or ]

let hd e = e @ [ i32 4; i32_sub; Load (I32_load, 0) ]

let wosize e = hd e @ [ i32 10; i32_shr_u ]

let tag_val e = hd e @ [ i32 0xff; i32_and ]

let header ~wosize ~tag ~color = Int32.of_int ((wosize lsl 10) + (color lsl 8) + tag)

let static_color = 3

let arity_closinfo f = field f 1 @ [ i32 24; i32_shr_s ]

let make_closinfo ~arity ~delta = Int32.of_int ((arity lsl 24) + (delta lsl 1) + 1)

let field_addr a i = a @ long_val i @ [ i32 2; i32_shl; i32_add ]

let thread env = [ Global_get (got_mem env.m "camlc_thread") ]

let sp_offset = 0

let stack_limit_offset = 4

let segment_limit_offset = 8

let cps_depth_offset = 20

let bounce_args_offset = 40

let seg_fn_offset = 1064

let seg_offset i = 1072 + (8 * i)

let get_sp env = thread env @ [ Load (I32_load, sp_offset) ]

let set_sp env e = thread env @ e @ [ Store (I32_store, sp_offset) ]

let stack_limit env = thread env @ [ Load (I32_load, stack_limit_offset) ]

let segment_limit env = thread env @ [ Load (I32_load, segment_limit_offset) ]

let caml_state env = [ Global_get (got_mem env.m "caml_state"); Load (I32_load, 0) ]

let young_limit_offset = 0

let young_ptr_offset = 8

let backtrace_active_offset () =
  failwith "c_of_ocaml: backtraces are not supported by the wasm backend"

let call env name params results =
  let f = import_func env.m name { params; results } in
  [ Call f ]

let call_v env name n = call env name (List.init ~len:n ~f:(fun _ -> I32)) [ I32 ]

let alloc_small env ~wosize ~tag =
  let dom = fresh env I32 in
  let p = fresh env I32 in
  caml_state env
  @ [ Local_tee dom
    ; Local_get dom
    ; Load (I32_load, young_ptr_offset)
    ; i32 (4 * (wosize + 1))
    ; i32_sub
    ; Local_tee p
    ; Store (I32_store, young_ptr_offset)
    ; Local_get p
    ; Local_get dom
    ; Load (I32_load, young_limit_offset)
    ; i32_lt_u
    ; If
        ( None
        , [ Hint false; Local_get dom; i32 wosize ]
          @ call env "camlc_alloc_small_gc" [ I32; I32 ] []
          @ [ Local_get dom; Load (I32_load, young_ptr_offset); Local_set p ]
        , [] )
    ; Local_get p
    ; I32_const (header ~wosize ~tag ~color:0)
    ; Store (I32_store, 0)
    ; Local_get p
    ; i32 4
    ; i32_add
    ]

let with_alloc env ~wosize ~tag init =
  let b = fresh env I32 in
  alloc_small env ~wosize ~tag @ [ Local_set b ] @ init b @ [ Local_get b ]

let double_wosize = 2

let custom_tag = 255

let box_double env e =
  let d = fresh env F64 in
  e
  @ [ Local_set d ]
  @ with_alloc env ~wosize:double_wosize ~tag:Obj.double_tag (fun b ->
      [ Local_get b; Local_get d; Store (F64_store, 0) ])

let custom_ops env name = [ Global_get (got_mem env.m name) ]

let box_custom env e ~t ~ops ~store ~wosize =
  let x = fresh env t in
  e
  @ [ Local_set x ]
  @ with_alloc env ~wosize ~tag:custom_tag (fun b ->
      [ Local_get b ]
      @ custom_ops env ops
      @ [ Store (I32_store, 0); Local_get b; Local_get x; Store (store, 4) ])

let box_int32 env e =
  box_custom env e ~t:I32 ~ops:"caml_int32_ops" ~store:I32_store ~wosize:2

let box_nativeint env e =
  box_custom env e ~t:I32 ~ops:"caml_nativeint_ops" ~store:I32_store ~wosize:2

let box_int64 env e =
  box_custom env e ~t:I64 ~ops:"caml_int64_ops" ~store:I64_store ~wosize:3

let box env r e =
  match r with
  | Value -> e
  | Double -> box_double env e
  | Unboxed_int64 -> box_int64 env e
  | Unboxed_int32 -> box_int32 env e
  | Unboxed_nativeint -> box_nativeint env e

let unbox r e =
  match r with
  | Value -> e
  | Double -> e @ [ Load (F64_load, 0) ]
  | Unboxed_int64 -> e @ [ Load (I64_load, 4) ]
  | Unboxed_int32 | Unboxed_nativeint -> e @ [ Load (I32_load, 4) ]

let zero_repr r =
  match r with
  | Value -> [ val_unit ]
  | Double -> [ F64_const 0L ]
  | Unboxed_int64 -> [ I64_const 0L ]
  | Unboxed_int32 | Unboxed_nativeint -> [ I32_const 0l ]

let is_young env a =
  a
  @ [ Global_get (got_mem env.m "caml_minor_heaps_end"); Load (I32_load, 0); i32_lt_u ]
  @ a
  @ [ Global_get (got_mem env.m "caml_minor_heaps_start")
    ; Load (I32_load, 0)
    ; i32_gt_u
    ; i32_and
    ]

let modify env a v =
  let pa = fresh env I32 in
  let pv = fresh env I32 in
  a
  @ [ Local_set pa ]
  @ v
  @ [ Local_set pv
    ; Local_get pv
    ; Local_get pa
    ; Load (I32_load, 0)
    ; i32_and
    ; i32 1
    ; i32_and
    ]
  @ [ If
        ( None
        , [ Local_get pa; Local_get pv; Store (I32_store, 0) ]
        , is_young env [ Local_get pa ]
          @ [ If
                ( None
                , [ Local_get pa; Local_get pv; Store (I32_store, 0) ]
                , [ Local_get pa; Local_get pv ]
                  @ call env "camlc_modify_major" [ I32; I32 ] [] )
            ] )
    ]

let string_length env s =
  let x = fresh env I32 in
  let last = fresh env I32 in
  s
  @ [ Local_set x ]
  @ wosize [ Local_get x ]
  @ [ i32 2
    ; i32_shl
    ; i32 1
    ; i32_sub
    ; Local_tee last
    ; Local_get x
    ; Local_get last
    ; i32_add
    ; Load (I32_load8_u, 0)
    ; i32_sub
    ]

let poll_needed env =
  caml_state env @ [ Load (I32_load, young_limit_offset); I32_const (-1l); i32_eq ]
