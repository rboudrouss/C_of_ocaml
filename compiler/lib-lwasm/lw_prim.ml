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

(* The analyses of lib-c rely on the classification of C_primitives *)

open! Stdlib
open Code
open! Lw_wasm
open Lw_rt
open! C_repr

type parg =
  { a_typ : Typing.typ
  ; a_const : constant option
  ; get : repr -> instr list
  ; length : instr list option
  }

type prim =
  | Plain of repr * instr list
  | Checked of instr list
  | Guarded of instr list * repr * instr list
  | Ccallv

let classification out name (args : parg list) =
  C_primitives.primitive
    out
    name
    (List.map args ~f:(fun a ->
         { C_primitives.a_typ = a.a_typ; a_const = a.a_const; get = (fun _ -> "_") }))

let ccall env name args =
  let n = List.length args in
  (if Option.is_some (String.drop_prefix ~prefix:"camlc_" name)
   then [ Global_get (got_func env.m name) ]
   else primitive_address env.m name ~arity:n)
  @ List.concat args
  @ call_v env (Printf.sprintf "camlc_ccall%d" n) (n + 1)

let raise_bound_error env = call_v env "camlc_raise_bound_error" 0

let raise_zero_divide env = call_v env "camlc_raise_zero_divide" 0

let tmp env t e =
  let x = fresh env t in
  e @ [ Local_set x ], [ Local_get x ]

let ops_of t =
  match t with
  | I64 -> `I64
  | I32 -> `I32
  | F64 -> `F64
  | F32 -> assert false

let cmp_op t op =
  match ops_of t, op with
  | `I32, "==" -> i32_eq
  | `I32, "!=" -> i32_ne
  | `I32, "<" -> i32_lt_s
  | `I32, "<=" -> i32_le_s
  | `I32, ">" -> i32_gt_s
  | `I32, ">=" -> i32_ge_s
  | `I64, "==" -> i64_eq
  | `I64, "!=" -> i64_ne
  | `I64, "<" -> i64_lt_s
  | `I64, "<=" -> i64_le_s
  | `I64, ">" -> i64_gt_s
  | `I64, ">=" -> i64_ge_s
  | `F64, "==" -> f64_eq
  | `F64, "!=" -> f64_ne
  | `F64, "<" -> f64_lt
  | `F64, "<=" -> f64_le
  | `F64, ">" -> f64_gt
  | `F64, ">=" -> f64_ge
  | _ -> assert false

let compare3 env t a b =
  let sa, a = tmp env t a in
  let sb, b = tmp env t b in
  val_long (sa @ sb @ a @ b @ [ cmp_op t ">" ] @ a @ b @ [ cmp_op t "<"; i32_sub ])

let float_compare env a b =
  let sa, a = tmp env F64 a in
  let sb, b = tmp env F64 b in
  val_long
    (sa
    @ sb
    @ a
    @ b
    @ [ f64_gt ]
    @ a
    @ b
    @ [ f64_lt; i32_sub ]
    @ a
    @ a
    @ [ f64_eq; i32_add ]
    @ b
    @ b
    @ [ f64_eq; i32_sub ])

let bswap32 env e =
  let s, x = tmp env I32 e in
  s
  @ x
  @ [ i32 24; i32_shr_u ]
  @ x
  @ [ i32 8; i32_shr_u; i32 0xff00; i32_and; i32_or ]
  @ x
  @ [ i32 8; i32_shl; i32 0xff0000; i32_and; i32_or ]
  @ x
  @ [ i32 24; i32_shl; i32_or ]

let bswap64 env e =
  let s, x = tmp env I64 e in
  s
  @ bswap32 env (x @ [ i32_wrap_i64 ])
  @ [ i64_extend_i32_u; I64_const 32L; i64_shl ]
  @ bswap32 env (x @ [ I64_const 32L; i64_shr_u; i32_wrap_i64 ])
  @ [ i64_extend_i32_u; i64_or ]

let float_binops =
  [ "caml_add_float", f64_add
  ; "caml_sub_float", f64_sub
  ; "caml_mul_float", f64_mul
  ; "caml_div_float", f64_div
  ]

let float_comparisons =
  [ "caml_eq_float", "=="
  ; "caml_neq_float", "!="
  ; "caml_lt_float", "<"
  ; "caml_le_float", "<="
  ; "caml_gt_float", ">"
  ; "caml_ge_float", ">="
  ]

let native_float_functions =
  [ "sqrt", f64_sqrt
  ; "floor", f64_floor
  ; "ceil", f64_ceil
  ; "fabs", f64_abs
  ; "trunc", f64_trunc
  ; "copysign", f64_copysign
  ]

let lookup l name =
  List.find_map l ~f:(fun (n, op) -> if String.equal n name then Some op else None)

let boxed_ints = C_primitives.boxed_ints

let check_bytes_access env s i width =
  let si, i = tmp env I32 i in
  si
  @ i
  @ [ i32 1; i32_shr_s; i32 0; i32_lt_s ]
  @ i
  @ [ i32 1; i32_shr_s ]
  @ string_length env s
  @ [ i32 width
    ; i32_sub
    ; i32_gt_s
    ; i32_or
    ; If (Some I32, raise_bound_error env, [ val_unit ])
    ]

let byte_addr s i = s @ long_val i @ [ i32_add ]

let ba_offset env vb dims fortran idx =
  let b = fresh env I32 in
  let ofs = fresh env I32 in
  let x = fresh env I32 in
  let fail = fresh_label () in
  let done_ = fresh_label () in
  let dim d = [ Local_get b; Load (I32_load, 16 + (4 * d)) ] in
  let order =
    let l = List.init ~len:dims ~f:Fun.id in
    if fortran then List.rev l else l
  in
  let body =
    List.concat_map order ~f:(fun d ->
        long_val (List.nth idx d)
        @ (if fortran then [ i32 1; i32_sub ] else [])
        @ [ Local_tee x ]
        @ dim d
        @ [ i32_ge_u; Br_if fail; Local_get ofs ]
        @ dim d
        @ [ i32_mul; Local_get x; i32_add; Local_set ofs ])
  in
  ( vb
    @ [ i32 4
      ; i32_add
      ; Local_set b
      ; Block
          ( done_
          , None
          , [ Block
                ( fail
                , None
                , [ Local_get b
                  ; Load (I32_load, 4)
                  ; i32 dims
                  ; i32_ne
                  ; Br_if fail
                  ; i32 0
                  ; Local_set ofs
                  ]
                  @ body
                  @ [ Br done_ ] )
            ; I32_const (-1l)
            ; Local_set ofs
            ] )
      ; Local_get ofs
      ]
  , b )

let ba_data b = [ Local_get b; Load (I32_load, 0) ]

let ba_generic env name n a =
  let get = Char.equal name.[8] 'g' in
  let dims = if get then n - 1 else n - 2 in
  let offset, b =
    ba_offset env (a 0) dims false (List.init ~len:dims ~f:(fun d -> a (d + 1)))
  in
  let ofs = fresh env I32 in
  let out = fresh_label () in
  let slow = fresh_label () in
  let int = fresh_label () in
  let i8s = fresh_label () in
  let u8 = fresh_label () in
  let i16s = fresh_label () in
  let u16 = fresh_label () in
  let addr shift =
    ba_data b
    @ [ Local_get ofs ]
    @ (if shift > 0 then [ i32 shift; i32_shl ] else [])
    @ [ i32_add ]
  in
  let case shift load store =
    if get
    then val_long (addr shift @ [ Load (load, 0) ]) @ [ Br out ]
    else addr shift @ long_val (a (n - 1)) @ [ Store (store, 0); val_unit; Br out ]
  in
  let dispatch =
    offset
    @ [ Local_tee ofs
      ; i32 0
      ; i32_lt_s
      ; Br_if slow
      ; Local_get b
      ; Load (I32_load, 8)
      ; i32 0x100
      ; i32_and
      ; Br_if slow
      ; Local_get b
      ; Load (I32_load, 8)
      ; i32 0xff
      ; i32_and
      ; Br_table
          ([ slow; slow; i8s; u8; i16s; u16; slow; slow; int; slow; slow; slow; u8 ], slow)
      ]
  in
  let nest =
    List.fold_left
      [ i8s, case 0 I32_load8_s I32_store8
      ; u8, case 0 I32_load8_u I32_store8
      ; i16s, case 1 I32_load16_s I32_store16
      ; u16, case 1 I32_load16_u I32_store16
      ; int, case 2 I32_load I32_store
      ]
      ~init:dispatch
      ~f:(fun body (l, code) -> Block (l, None, body) :: code)
  in
  [ Block
      (out, Some I32, Block (slow, None, nest) :: ccall env name (List.init ~len:n ~f:a))
  ]

let ba_dim env name a =
  let d = Char.code name.[11] - Char.code '1' in
  let b = fresh env I32 in
  a 0
  @ [ i32 4
    ; i32_add
    ; Local_tee b
    ; Load (I32_load, 4)
    ; i32 d
    ; i32_gt_s
    ; If
        ( Some I32
        , val_long [ Local_get b; Load (I32_load, 16 + (4 * d)) ]
        , ccall env name [ a 0 ] )
    ]

let ba_element (kind : Optimization_hint.Bigarray.kind) =
  match kind with
  | Float32 -> 4, `F32
  | Float64 -> 8, `F64
  | Int8_signed -> 1, `I8s
  | Int8_unsigned -> 1, `I8u
  | Int16_signed -> 2, `I16s
  | Int16_unsigned -> 2, `I16u
  | Int32 -> 4, `I32
  | Int64 -> 8, `I64
  | Int -> 4, `Int
  | Nativeint -> 4, `Nat
  | Float16 | Float32_t | Complex32 | Complex64 -> assert false

let translate env data name (args : parg list) =
  let n = List.length args in
  let arg r i = (List.nth args i).get r in
  let value i = arg Value i in
  let wosize_of i =
    match (List.nth args i).length with
    | Some l -> l
    | None -> wosize (value i)
  in
  let unit_name i =
    match (List.nth args i).a_const with
    | Some (String s | NativeString (Byte s | Utf (Utf8 s))) -> s
    | _ -> failwith (Printf.sprintf "c_of_ocaml: %s: unknown unit" name)
  in
  let c_string s = Lw_data.address (Lw_data.c_string data s) in
  let boxed_int_op =
    List.find_map boxed_ints ~f:(fun (t, r) ->
        let p = "caml_" ^ t ^ "_" in
        if
          String.length name > String.length p
          && String.equal (String.sub name ~pos:0 ~len:(String.length p)) p
        then
          Some
            ( r
            , String.sub
                name
                ~pos:(String.length p)
                ~len:(String.length name - String.length p) )
        else None)
  in
  let boxed_int_of t' =
    List.find_map boxed_ints ~f:(fun (t, r) -> if String.equal t t' then Some r else None)
  in
  let wt r = wasm_type r in
  let is64 r = Poly.equal (wt r) I64 in
  let pure (r, e) = Plain (r, e) in
  let checked_call f args =
    Checked (List.concat args @ call_v env f (List.length args))
  in
  match
    ( lookup float_binops name
    , lookup float_comparisons name
    , lookup C_primitives.float_functions name
    , n )
  with
  | Some op, _, _, 2 -> pure (Double, arg Double 0 @ arg Double 1 @ [ op ])
  | _, Some op, _, 2 ->
      pure (Value, val_bool (arg Double 0 @ arg Double 1 @ [ cmp_op F64 op ]))
  | _, _, Some f, _ -> (
      let a = List.concat (List.init ~len:n ~f:(fun i -> arg Double i)) in
      match lookup native_float_functions f with
      | Some op -> pure (Double, a @ [ op ])
      | None -> pure (Double, a @ call env f (List.init ~len:n ~f:(fun _ -> F64)) [ F64 ])
      )
  | _ -> (
      let spec =
        C_primitives.specialized_comparison
          name
          (List.map args ~f:(fun a ->
               { C_primitives.a_typ = a.a_typ; a_const = a.a_const; get = (fun _ -> "") }))
      in
      match spec, boxed_int_op with
      | Some ("compare", `Int), _ -> pure (Value, compare3 env I32 (value 0) (value 1))
      | Some (op, `Int), _ ->
          pure (Value, val_bool (value 0 @ value 1 @ [ cmp_op I32 op ]))
      | Some ("compare", `Number Double), _ ->
          pure (Value, float_compare env (arg Double 0) (arg Double 1))
      | Some ("compare", `Number r), _ ->
          pure (Value, compare3 env (wt r) (arg r 0) (arg r 1))
      | Some (op, `Number r), _ ->
          pure (Value, val_bool (arg r 0 @ arg r 1 @ [ cmp_op (wt r) op ]))
      | None, Some (r, op)
        when n = 2
             && List.exists C_primitives.boxed_int_binops ~f:(fun (o, _) ->
                 String.equal o op) ->
          let ins =
            match op, is64 r with
            | "add", false -> i32_add
            | "sub", false -> i32_sub
            | "mul", false -> i32_mul
            | "and", false -> i32_and
            | "or", false -> i32_or
            | "xor", false -> i32_xor
            | "add", true -> i64_add
            | "sub", true -> i64_sub
            | "mul", true -> i64_mul
            | "and", true -> i64_and
            | "or", true -> i64_or
            | "xor", true -> i64_xor
            | _ -> assert false
          in
          pure (r, arg r 0 @ arg r 1 @ [ ins ])
      | None, Some (r, (("div" | "mod") as op)) when n = 2 ->
          let zero, minus_one, eq, div, rem, sub =
            if is64 r
            then
              [ I64_const 0L ], [ I64_const (-1L) ], i64_eq, i64_div_s, i64_rem_s, i64_sub
            else
              [ I32_const 0l ], [ I32_const (-1l) ], i32_eq, i32_div_s, i32_rem_s, i32_sub
          in
          Guarded
            ( arg r 1 @ zero @ [ eq; If (Some I32, raise_zero_divide env, [ val_unit ]) ]
            , r
            , arg r 1
              @ minus_one
              @ [ eq
                ; If
                    ( Some (wt r)
                    , (if String.equal op "div" then zero @ arg r 0 @ [ sub ] else zero)
                    , arg r 0 @ arg r 1 @ [ (if String.equal op "div" then div else rem) ]
                    )
                ] )
      | None, Some (r, "neg") when n = 1 ->
          pure
            ( r
            , if is64 r
              then [ I64_const 0L ] @ arg r 0 @ [ i64_sub ]
              else [ I32_const 0l ] @ arg r 0 @ [ i32_sub ] )
      | None, Some (r, (("shift_left" | "shift_right" | "shift_right_unsigned") as op))
        when n = 2 ->
          let count = long_val (value 1) in
          if is64 r
          then
            pure
              ( r
              , arg r 0
                @ count
                @ [ i64_extend_i32_u
                  ; (match op with
                    | "shift_left" -> i64_shl
                    | "shift_right" -> i64_shr_s
                    | _ -> i64_shr_u)
                  ] )
          else
            pure
              ( r
              , arg r 0
                @ count
                @ [ (match op with
                    | "shift_left" -> i32_shl
                    | "shift_right" -> i32_shr_s
                    | _ -> i32_shr_u)
                  ] )
      | None, Some (r, "of_int") when n = 1 ->
          pure (r, long_val (value 0) @ if is64 r then [ i64_extend_i32_s ] else [])
      | None, Some (r, "to_int") when n = 1 ->
          pure (Value, val_long (arg r 0 @ if is64 r then [ i32_wrap_i64 ] else []))
      | None, Some (r, "of_float") when n = 1 ->
          pure
            ( r
            , arg Double 0
              @ [ (if is64 r then i64_trunc_sat_f64_s else i32_trunc_sat_f64_s) ] )
      | None, Some (r, "to_float") when n = 1 ->
          pure
            ( Double
            , arg r 0 @ [ (if is64 r then f64_convert_i64_s else f64_convert_i32_s) ] )
      | None, Some (r, "compare") when n = 2 ->
          pure (Value, compare3 env (wt r) (arg r 0) (arg r 1))
      | None, Some (r, conv)
        when n = 1
             && String.length conv > 3
             && Option.is_some
                  (boxed_int_of (String.sub conv ~pos:3 ~len:(String.length conv - 3)))
        -> (
          let other =
            Option.get
              (boxed_int_of (String.sub conv ~pos:3 ~len:(String.length conv - 3)))
          in
          let convert ~src ~dst e =
            match is64 src, is64 dst with
            | true, false -> e @ [ i32_wrap_i64 ]
            | false, true -> e @ [ i64_extend_i32_s ]
            | _ -> e
          in
          match String.sub conv ~pos:0 ~len:3 with
          | "of_" -> pure (r, convert ~src:other ~dst:r (arg other 0))
          | "to_" -> pure (other, convert ~src:r ~dst:other (arg r 0))
          | _ -> assert false)
      | None, Some (r, "bswap") when n = 1 ->
          pure (r, if is64 r then bswap64 env (arg r 0) else bswap32 env (arg r 0))
      | None, Some (Unboxed_int64, "bits_of_float") when n = 1 ->
          pure (Unboxed_int64, arg Double 0 @ [ i64_reinterpret_f64 ])
      | None, Some (Unboxed_int64, "float_of_bits") when n = 1 ->
          pure (Double, arg Unboxed_int64 0 @ [ f64_reinterpret_i64 ])
      | _ -> (
          match name, n with
          | "caml_bswap16", 1 ->
              let s, x = tmp env I32 (long_val (value 0)) in
              pure
                ( Value
                , val_long
                    (s
                    @ x
                    @ [ i32 0xff; i32_and; i32 8; i32_shl ]
                    @ x
                    @ [ i32 8; i32_shr_u; i32 0xff; i32_and; i32_or ]) )
          | "caml_neg_float", 1 -> pure (Double, arg Double 0 @ [ f64_neg ])
          | "caml_float_of_int", 1 ->
              pure (Double, long_val (value 0) @ [ f64_convert_i32_s ])
          | "caml_int_of_float", 1 ->
              pure (Value, val_long (arg Double 0 @ [ i32_trunc_sat_f64_s ]))
          | "caml_float_compare", 2 ->
              pure (Value, float_compare env (arg Double 0) (arg Double 1))
          | "caml_floatarray_unsafe_get", 2 ->
              pure
                ( Double
                , value 0
                  @ long_val (value 1)
                  @ [ i32 3; i32_shl; i32_add; Load (F64_load, 0) ] )
          | "caml_floatarray_unsafe_set", 3 ->
              pure
                ( Value
                , value 0
                  @ long_val (value 1)
                  @ [ i32 3; i32_shl; i32_add ]
                  @ arg Double 2
                  @ [ Store (F64_store, 0); val_unit ] )
          | ( ( "caml_ba_get_1"
              | "caml_ba_get_2"
              | "caml_ba_get_3"
              | "caml_ba_set_1"
              | "caml_ba_set_2"
              | "caml_ba_set_3" )
            , _ )
            when Option.is_some (Typing.specialized_bigarray (List.hd args).a_typ) ->
              let { Optimization_hint.Bigarray.kind; layout; _ } =
                Option.get (Typing.specialized_bigarray (List.hd args).a_typ)
              in
              let get = Char.equal name.[8] 'g' in
              let dims = if get then n - 1 else n - 2 in
              let fortran =
                match layout with
                | C -> false
                | Fortran -> true
              in
              let idx = List.init ~len:dims ~f:(fun d -> value (d + 1)) in
              let offset, b = ba_offset env (value 0) dims fortran idx in
              let ofs = fresh env I32 in
              let raise_it =
                if get
                then ccall env name (List.init ~len:n ~f:value)
                else ccall env name (List.init ~len:(n - 1) ~f:value @ [ [ val_unit ] ])
              in
              let check =
                offset
                @ [ Local_tee ofs
                  ; i32 0
                  ; i32_lt_s
                  ; If (Some I32, raise_it, [ val_unit ])
                  ]
              in
              let size, k = ba_element kind in
              let addr =
                ba_data b
                @ [ Local_get ofs ]
                @ (if size > 1
                   then
                     [ i32
                         (match size with
                         | 2 -> 1
                         | 4 -> 2
                         | _ -> 3)
                     ; i32_shl
                     ]
                   else [])
                @ [ i32_add ]
              in
              if get
              then
                let r, e =
                  match k with
                  | `F32 -> Double, addr @ [ Load (F32_load, 0); f64_promote_f32 ]
                  | `F64 -> Double, addr @ [ Load (F64_load, 0) ]
                  | `I8s -> Value, val_long (addr @ [ Load (I32_load8_s, 0) ])
                  | `I8u -> Value, val_long (addr @ [ Load (I32_load8_u, 0) ])
                  | `I16s -> Value, val_long (addr @ [ Load (I32_load16_s, 0) ])
                  | `I16u -> Value, val_long (addr @ [ Load (I32_load16_u, 0) ])
                  | `I32 -> Unboxed_int32, addr @ [ Load (I32_load, 0) ]
                  | `I64 -> Unboxed_int64, addr @ [ Load (I64_load, 0) ]
                  | `Int -> Value, val_long (addr @ [ Load (I32_load, 0) ])
                  | `Nat -> Unboxed_nativeint, addr @ [ Load (I32_load, 0) ]
                in
                Guarded (check, r, e)
              else
                let v = List.nth args (n - 1) in
                let store =
                  match k with
                  | `F32 -> addr @ v.get Double @ [ f32_demote_f64; Store (F32_store, 0) ]
                  | `F64 -> addr @ v.get Double @ [ Store (F64_store, 0) ]
                  | `I8s | `I8u ->
                      addr @ long_val (v.get Value) @ [ Store (I32_store8, 0) ]
                  | `I16s | `I16u ->
                      addr @ long_val (v.get Value) @ [ Store (I32_store16, 0) ]
                  | `I32 -> addr @ v.get Unboxed_int32 @ [ Store (I32_store, 0) ]
                  | `I64 -> addr @ v.get Unboxed_int64 @ [ Store (I64_store, 0) ]
                  | `Int -> addr @ long_val (v.get Value) @ [ Store (I32_store, 0) ]
                  | `Nat -> addr @ v.get Unboxed_nativeint @ [ Store (I32_store, 0) ]
                in
                Guarded (check, Value, store @ [ val_unit ])
          | ("caml_string_get32" | "caml_bytes_get32"), 2 ->
              Guarded
                ( check_bytes_access env (value 0) (value 1) 4
                , Unboxed_int32
                , byte_addr (value 0) (value 1) @ [ Load (I32_load, 0) ] )
          | ("caml_string_get64" | "caml_bytes_get64"), 2 ->
              Guarded
                ( check_bytes_access env (value 0) (value 1) 8
                , Unboxed_int64
                , byte_addr (value 0) (value 1) @ [ Load (I64_load, 0) ] )
          | "caml_bytes_set32", 3 ->
              Guarded
                ( check_bytes_access env (value 0) (value 1) 4
                , Value
                , byte_addr (value 0) (value 1)
                  @ arg Unboxed_int32 2
                  @ [ Store (I32_store, 0); val_unit ] )
          | "caml_bytes_set64", 3 ->
              Guarded
                ( check_bytes_access env (value 0) (value 1) 8
                , Value
                , byte_addr (value 0) (value 1)
                  @ arg Unboxed_int64 2
                  @ [ Store (I64_store, 0); val_unit ] )
          | "%identity", 1 -> pure (Value, value 0)
          | ("caml_bytes_of_string" | "caml_string_of_bytes"), 1 -> pure (Value, value 0)
          | _ -> (
              let a i = value i in
              let plain e = Plain (Value, e) in
              match name, n with
              | "%int_add", 2 -> plain (a 0 @ a 1 @ [ i32_add; i32 1; i32_sub ])
              | "%int_sub", 2 -> plain (a 0 @ a 1 @ [ i32_sub; i32 1; i32_add ])
              | ("%int_mul" | "%direct_int_mul"), 2 ->
                  plain
                    (a 0
                    @ [ i32 1; i32_sub ]
                    @ long_val (a 1)
                    @ [ i32_mul; i32 1; i32_add ])
              | "%int_neg", 1 -> plain ([ i32 2 ] @ a 0 @ [ i32_sub ])
              | "%int_and", 2 -> plain (a 0 @ a 1 @ [ i32_and ])
              | "%int_or", 2 -> plain (a 0 @ a 1 @ [ i32_or ])
              | "%int_xor", 2 -> plain (a 0 @ a 1 @ [ i32_xor; i32 1; i32_or ])
              | "%int_lsl", 2 ->
                  plain
                    (a 0
                    @ [ i32 1; i32_sub ]
                    @ long_val (a 1)
                    @ [ i32_shl; i32 1; i32_add ])
              | "%int_lsr", 2 ->
                  plain (a 0 @ long_val (a 1) @ [ i32_shr_u; i32 1; i32_or ])
              | "%int_asr", 2 ->
                  plain (a 0 @ long_val (a 1) @ [ i32_shr_s; i32 1; i32_or ])
              | "%direct_int_div", 2 ->
                  plain (val_long (long_val (a 0) @ long_val (a 1) @ [ i32_div_s ]))
              | "%direct_int_mod", 2 ->
                  plain (val_long (long_val (a 0) @ long_val (a 1) @ [ i32_rem_s ]))
              | (("%int_div" | "%int_mod") as op), 2 ->
                  Checked
                    (a 1
                    @ [ val_int 0
                      ; i32_eq
                      ; If
                          ( Some I32
                          , raise_zero_divide env
                          , val_long
                              (long_val (a 0)
                              @ long_val (a 1)
                              @ [ (if String.equal op "%int_div"
                                   then i32_div_s
                                   else i32_rem_s)
                                ]) )
                      ])
              | "caml_int_compare", 2 -> plain (compare3 env I32 (a 0) (a 1))
              | "%direct_obj_tag", 1 -> plain (val_long (tag_val (a 0)))
              | ("caml_ml_string_length" | "caml_ml_bytes_length"), 1 ->
                  plain (val_long (string_length env (a 0)))
              | ("caml_string_unsafe_get" | "caml_bytes_unsafe_get"), 2 ->
                  plain (val_long (byte_addr (a 0) (a 1) @ [ Load (I32_load8_u, 0) ]))
              | ("caml_string_unsafe_set" | "caml_bytes_unsafe_set"), 3 ->
                  plain
                    (byte_addr (a 0) (a 1)
                    @ long_val (a 2)
                    @ [ Store (I32_store8, 0); val_unit ])
              | ("caml_string_get" | "caml_bytes_get"), 2 ->
                  Checked
                    (long_val (a 1)
                    @ string_length env (a 0)
                    @ [ i32_ge_u
                      ; If
                          ( Some I32
                          , raise_bound_error env
                          , val_long (byte_addr (a 0) (a 1) @ [ Load (I32_load8_u, 0) ])
                          )
                      ])
              | ("caml_string_set" | "caml_bytes_set"), 3 ->
                  Checked
                    (long_val (a 1)
                    @ string_length env (a 0)
                    @ [ i32_ge_u
                      ; If
                          ( Some I32
                          , raise_bound_error env
                          , byte_addr (a 0) (a 1)
                            @ long_val (a 2)
                            @ [ Store (I32_store8, 0); val_unit ] )
                      ])
              | ("caml_string_get16" | "caml_bytes_get16"), 2 ->
                  Guarded
                    ( check_bytes_access env (a 0) (a 1) 2
                    , Value
                    , val_long (byte_addr (a 0) (a 1) @ [ Load (I32_load16_u, 0) ]) )
              | "caml_bytes_set16", 3 ->
                  Guarded
                    ( check_bytes_access env (a 0) (a 1) 2
                    , Value
                    , byte_addr (a 0) (a 1)
                      @ long_val (a 2)
                      @ [ Store (I32_store16, 0); val_unit ] )
              | ( ( "caml_ba_get_1"
                  | "caml_ba_get_2"
                  | "caml_ba_get_3"
                  | "caml_ba_set_1"
                  | "caml_ba_set_2"
                  | "caml_ba_set_3" )
                , _ ) -> Checked (ba_generic env name n a)
              | ("caml_ba_dim_1" | "caml_ba_dim_2" | "caml_ba_dim_3"), 1 ->
                  Checked (ba_dim env name a)
              | "caml_check_bound", 2 ->
                  Guarded
                    ( long_val (a 1)
                      @ wosize_of 0
                      @ [ i32_ge_u; If (Some I32, raise_bound_error env, [ val_unit ]) ]
                    , Value
                    , a 0 )
              | "caml_check_bound_float", 2 ->
                  Guarded
                    ( long_val (a 1)
                      @ wosize_of 0
                      @ [ i32 1
                        ; i32_shr_u
                        ; i32_ge_u
                        ; If (Some I32, raise_bound_error env, [ val_unit ])
                        ]
                    , Value
                    , a 0 )
              | "caml_check_bound_gen", 2 ->
                  let s, x = tmp env I32 (a 0) in
                  Guarded
                    ( s
                      @ long_val (a 1)
                      @ wosize x
                      @ wosize x
                      @ [ i32 1; i32_shr_u ]
                      @ tag_val x
                      @ [ i32 Obj.double_array_tag
                        ; i32_ne
                        ; Select
                        ; i32_ge_u
                        ; If (Some I32, raise_bound_error env, [ val_unit ])
                        ]
                    , Value
                    , a 0 )
              | "caml_array_unsafe_get", 2 ->
                  let s, x = tmp env I32 (a 0) in
                  plain
                    (s
                    @ tag_val x
                    @ [ i32 Obj.double_array_tag
                      ; i32_eq
                      ; If
                          ( Some I32
                          , box_double
                              env
                              (x
                              @ long_val (a 1)
                              @ [ i32 3; i32_shl; i32_add; Load (F64_load, 0) ])
                          , field_addr x (a 1) @ [ Load (I32_load, 0) ] )
                      ])
              | "caml_array_unsafe_set", 3 ->
                  let s, x = tmp env I32 (a 0) in
                  plain
                    (s
                    @ tag_val x
                    @ [ i32 Obj.double_array_tag
                      ; i32_eq
                      ; If
                          ( None
                          , x
                            @ long_val (a 1)
                            @ [ i32 3; i32_shl; i32_add ]
                            @ a 2
                            @ [ Load (F64_load, 0); Store (F64_store, 0) ]
                          , modify env (field_addr x (a 1)) (a 2) )
                      ; val_unit
                      ])
              | "caml_array_unsafe_set_addr", 3 ->
                  plain (modify env (field_addr (a 0) (a 1)) (a 2) @ [ val_unit ])
              | "caml_string_concat", 2 ->
                  plain (a 0 @ a 1 @ call_v env "camlc_string_concat" 2)
              | "caml_format_int", 2 -> checked_call "camlc_format_int" [ a 0; a 1 ]
              | "caml_create_bytes", 1 -> checked_call "camlc_create_bytes" [ a 0 ]
              | "caml_int_of_string", 1 -> checked_call "camlc_int_of_string" [ a 0 ]
              | ( ( "caml_compare"
                  | "caml_equal"
                  | "caml_notequal"
                  | "caml_lessthan"
                  | "caml_lessequal"
                  | "caml_greaterthan"
                  | "caml_greaterequal" )
                , 2 ) ->
                  checked_call
                    ("camlc_" ^ String.sub name ~pos:5 ~len:(String.length name - 5))
                    [ a 0; a 1 ]
              | "caml_register_global", 2 ->
                  plain (c_string (unit_name 1) @ a 0 @ call_v env "camlc_register_unit" 2)
              | "caml_get_global", 1 ->
                  checked_call "camlc_get_unit" [ c_string (unit_name 0) ]
              | "caml_get_global_predef", 1 ->
                  let exn = unit_name 0 in
                  let rec index i =
                    if i = Array.length Runtimedef.builtin_exceptions
                    then failwith (Printf.sprintf "c_of_ocaml: unknown exception %s" exn)
                    else if String.equal Runtimedef.builtin_exceptions.(i) exn
                    then i
                    else index (i + 1)
                  in
                  plain
                    (field
                       [ Global_get (got_mem env.m "caml_global_data")
                       ; Load (I32_load, 0)
                       ]
                       (index 0))
              | "caml_register_global_predef", _ -> plain [ val_unit ]
              | "caml_register_global_by_index", 2 ->
                  plain
                    (field_addr
                       [ Global_get (got_mem env.m "caml_global_data")
                       ; Load (I32_load, 0)
                       ]
                       (a 1)
                    @ a 0
                    @ call env "caml_modify" [ I32; I32 ] []
                    @ [ val_unit ])
              | "caml_get_global_data", 0 ->
                  plain
                    [ Global_get (got_mem env.m "caml_global_data"); Load (I32_load, 0) ]
              | "caml_oo_cache_id", 0 -> plain (call_v env "camlc_oo_cache_id" 0)
              | "caml_get_cached_method", 3 ->
                  let meths = fresh env I32 in
                  let ofs = fresh env I32 in
                  let st, tg = tmp env I32 (a 1) in
                  plain
                    (st
                    @ field (a 0) 0
                    @ [ Local_set meths ]
                    @ a 2
                    @ [ i32 1
                      ; i32_sub
                      ; Load (I32_load, 0)
                      ; Local_get meths
                      ; Load (I32_load, 4)
                      ; i32_and
                      ; Local_set ofs
                      ]
                    @ [ Local_get meths; Local_get ofs; i32_add; Load (I32_load, 12) ]
                    @ tg
                    @ [ i32_eq
                      ; If
                          ( Some I32
                          , [ Local_get meths
                            ; Local_get ofs
                            ; i32_add
                            ; Load (I32_load, 8)
                            ]
                          , a 0 @ tg @ a 2 @ call_v env "camlc_get_cached_method" 3 )
                      ])
              | ( ( "%perform"
                  | "%reperform"
                  | "%resume"
                  | "%with_stack"
                  | "%with_stack_bind" )
                , _ ) -> Checked (call_v env "camlc_raise_unhandled_effect" 0)
              | ( ( "caml_perform_effect"
                  | "caml_reperform_effect"
                  | "caml_resume_stack"
                  | "caml_resume"
                  | "caml_raise_unhandled" )
                , _ )
                when C_repr.double_translation () ->
                  Checked
                    (List.concat (List.init ~len:n ~f:a)
                    @ call_v
                        env
                        ("camlc" ^ String.sub name ~pos:4 ~len:(String.length name - 4))
                        n)
              | ( ( "caml_alloc_stack"
                  | "caml_push_trap"
                  | "caml_pop_trap"
                  | "caml_continuation_use_noexc"
                  | "caml_continuation_use_and_update_handler_noexc" )
                , _ )
                when C_repr.double_translation () ->
                  plain
                    (List.concat (List.init ~len:n ~f:a)
                    @ call_v
                        env
                        ("camlc" ^ String.sub name ~pos:4 ~len:(String.length name - 4))
                        n)
              | "caml_maybe_attach_backtrace", 2 when C_repr.double_translation () ->
                  plain (a 0)
              | "caml_alloc_dummy_function", 2 ->
                  Checked (ccall env "camlc_alloc_dummy_function" [ a 0; a 1 ])
              | "caml_ml_gc_ramp_up", 1 ->
                  Checked (ccall env "camlc_ml_gc_ramp_up" [ a 0 ])
              | "caml_domain_spawn", 2 ->
                  Checked (ccall env "camlc_domain_spawn" [ a 0; a 1 ])
              | ( ( "caml_output_value"
                  | "caml_output_value_to_bytes"
                  | "caml_output_value_to_string"
                  | "caml_output_value_to_buffer"
                  | "caml_input_value"
                  | "caml_input_value_from_bytes" )
                , _ ) ->
                  Checked
                    (ccall
                       env
                       ("camlc" ^ String.sub name ~pos:4 ~len:(String.length name - 4))
                       (List.init ~len:n ~f:a))
              | _ ->
                  if String.length name > 0 && Char.equal name.[0] '%'
                  then
                    failwith (Printf.sprintf "c_of_ocaml: unsupported primitive %s" name);
                  if StringSet.mem name C_primitives.noraise_primitives && n <= 5
                  then plain (List.concat (List.init ~len:n ~f:a) @ call_v env name n)
                  else if n <= 5
                  then Checked (ccall env name (List.init ~len:n ~f:a))
                  else Ccallv)))

let primitive env data out name args =
  let c = classification out name args in
  let p = translate env data name args in
  (match c, p with
  | C_primitives.Plain (r, _, _), Plain (r', _) when repr_equal r r' -> ()
  | Checked _, Checked _ | Ccallv, Ccallv -> ()
  | Guarded (_, r, _), Guarded (_, r', _) when repr_equal r r' -> ()
  | _ ->
      failwith (Printf.sprintf "c_of_ocaml: wasm translation of %s differs from C" name));
  p
