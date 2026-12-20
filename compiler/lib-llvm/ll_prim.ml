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

(* The primitives *)

open! Stdlib
open Code
open! Ll_ir
open! Ll_ctx
open! Ll_value

type arg =
  { typ : Typing.typ
  ; get : repr -> string
  ; const : constant option
  }

let prim_arg ctx a =
  match a with
  | Pv x ->
      { typ = Typing.var_type ctx.p.types x
      ; get = (fun r -> as_repr ctx r x)
      ; const = None
      }
  | Pc c ->
      { typ = Typing.constant_type c
      ; get = (fun r -> Ll_data.constant_repr ctx.p.out c r)
      ; const = Some c
      }

let args_text l = String.concat ~sep:", " (List.map l ~f:(fun (t, v) -> t ^ " " ^ v))

(* A call of a C function returning a value; [gc]: it may trigger a GC *)
let c_call ctx ~gc name args =
  if gc then record_sp ctx;
  ins
    ctx.b
    "call ptr addrspace(1) @%s(%s)%s"
    name
    (args_text args)
    (if gc then call_site ctx else " " ^ leaf)

let vals l = List.map l ~f:(fun v -> vt, v)

let declare_prim ctx name n =
  (match String.Hashtbl.find_opt ctx.p.primitives name with
  | Some n' when n <> n' ->
      failwith
        (Printf.sprintf
           "llvm_of_ocaml: primitive %s called with %d and %d arguments"
           name
           n
           n')
  | _ -> String.Hashtbl.replace ctx.p.primitives name n);
  if n <= 5
  then Ll_data.declare_c ctx.p.out name n
  else
    Ll_data.declare
      ctx.p.out
      name
      (Printf.sprintf "declare ptr addrspace(1) @%s(ptr, i32)" name)

(* A C primitive of the runtime, through a wrapper turning its exceptions
   into exception results *)
let ccall ctx traps name args =
  let n = List.length args in
  (* The functions of the runtime are declared by the prelude *)
  if not (String.length name > 6 && String.equal (String.sub name ~pos:0 ~len:6) "camll_")
  then declare_prim ctx name n;
  let r =
    if n <= 5
    then
      c_call
        ctx
        ~gc:true
        (Printf.sprintf "camll_ccall%d" n)
        (("ptr", "@" ^ name) :: vals args)
    else
      let a = alloca ctx.b (Printf.sprintf "[%d x ptr addrspace(1)]" n) in
      List.iteri args ~f:(fun i v ->
          emitf
            ctx.b
            "store ptr addrspace(1) %s, ptr %s"
            v
            (ins ctx.b "getelementptr ptr addrspace(1), ptr %s, iW %d" a i));
      c_call
        ctx
        ~gc:true
        "camll_ccallv"
        [ "ptr", "@" ^ name; "ptr", a; "i32", string_of_int n ]
  in
  check_exn ctx traps r;
  r

(* A call returning a value or an exception result *)
let checked ctx traps ~gc name args =
  let r = c_call ctx ~gc name (vals args) in
  check_exn ctx traps r;
  r

let raise_with ctx traps name =
  let r = c_call ctx ~gc:true name [] in
  check_exn ctx traps r;
  emit ctx.b "unreachable"

(* Branch to a block raising the exception returned by the runtime
   function [name] when [c] holds *)
let guard ctx traps c name =
  let x = fresh_label ctx.b "R" in
  let n = fresh_label ctx.b "N" in
  emitf ctx.b "br i1 %s, label %%%s, label %%%s, %s" c x n unlikely;
  switch_to ctx.b x;
  raise_with ctx traps name;
  switch_to ctx.b n

let bound_check ctx traps i len =
  (* [i] untagged, as unsigned *)
  guard ctx traps (ins ctx.b "icmp uge iW %s, %s" i len) "camll_raise_bound_error"

let string_length ctx s =
  let ws = wosize ctx.b s in
  let last = ins ctx.b "sub iW %s, 1" (ins ctx.b "mul iW %s, %d" ws (word_size ())) in
  let byte =
    ins
      ctx.b
      "load i8, ptr addrspace(1) %s"
      (ins ctx.b "getelementptr i8, ptr addrspace(1) %s, iW %s" s last)
  in
  ins ctx.b "sub iW %s, %s" last (ins ctx.b "zext i8 %s to iW" byte)

(* An access of [width] bytes at [i] (untagged) *)
let bytes_access_check ctx traps s i width =
  let last = ins ctx.b "sub iW %s, %d" (string_length ctx s) width in
  let neg = ins ctx.b "icmp slt iW %s, 0" i in
  let over = ins ctx.b "icmp sgt iW %s, %s" i last in
  guard ctx traps (ins ctx.b "or i1 %s, %s" neg over) "camll_raise_bound_error"

let byte_addr ctx s i = ins ctx.b "getelementptr i8, ptr addrspace(1) %s, iW %s" s i

(* Bigarrays whose kind and layout are known: direct accesses, the
   primitive of the runtime raising when an index is out of bounds *)
let bigarray_element (kind : Optimization_hint.Bigarray.kind) =
  (* The LLVM type of the elements, their representation, and the
     conversions from and to it *)
  match kind with
  | Float32 -> "float", Dbl, `Fext
  | Float64 -> "double", Dbl, `Same
  | Int8_signed -> "i8", Tag, `Sint
  | Int8_unsigned -> "i8", Tag, `Uint
  | Int16_signed -> "i16", Tag, `Sint
  | Int16_unsigned -> "i16", Tag, `Uint
  | Int32 -> "i32", I32, `Same
  | Int64 -> "i64", I64, `Same
  | Int -> "iW", Tag, `Sint
  | Nativeint -> "iW", Nat, `Same
  | Float16 | Float32_t | Complex32 | Complex64 -> assert false

let bigarray_access ctx traps name (args : arg list) (ba : Optimization_hint.Bigarray.t) =
  let b = ctx.b in
  let n = List.length args in
  let get = Char.equal name.[8] 'g' in
  let dims = if get then n - 1 else n - 2 in
  let t, r, conv = bigarray_element ba.kind in
  let vals = List.map args ~f:(fun a -> a.get Val) in
  let v = List.hd vals in
  let stored =
    if get
    then None
    else
      let a = List.nth args (n - 1) in
      Some (a.get r)
  in
  (* struct caml_ba_array: data, num_dims, flags, proxy, dim[] *)
  let field i =
    ins
      b
      "getelementptr inbounds i8, ptr addrspace(1) %s, iW %d"
      v
      (word_size () * (1 + i))
  in
  let data = ins b "load ptr, ptr addrspace(1) %s, %s" (field 0) tbaa_bigarray in
  let ok =
    ref
      (ins
         b
         "icmp eq iW %s, %d"
         (ins b "load iW, ptr addrspace(1) %s, %s" (field 1) tbaa_bigarray)
         dims)
  in
  let idx = List.init ~len:dims ~f:(fun d -> untag b ((List.nth args (d + 1)).get Tag)) in
  let dim d = ins b "load iW, ptr addrspace(1) %s, %s" (field (4 + d)) tbaa_bigarray in
  let ofs =
    let order = List.init ~len:dims ~f:(fun d -> d) in
    let order =
      if Poly.equal ba.layout Optimization_hint.Bigarray.C then order else List.rev order
    in
    List.fold_left order ~init:"0" ~f:(fun acc d ->
        let i = List.nth idx d in
        let i =
          if Poly.equal ba.layout Optimization_hint.Bigarray.C
          then i
          else ins b "sub iW %s, 1" i
        in
        let dd = dim d in
        ok := ins b "and i1 %s, %s" !ok (ins b "icmp ult iW %s, %s" i dd);
        ins b "add iW %s, %s" (ins b "mul iW %s, %s" acc dd) i)
  in
  let fast = fresh_label b "B"
  and slow = fresh_label b "B"
  and join = fresh_label b "B" in
  emitf b "br i1 %s, label %%%s, label %%%s, %s" !ok fast slow likely;
  switch_to b fast;
  let addr = ins b "getelementptr %s, ptr %s, iW %s" t data ofs in
  let fast_result =
    if get
    then
      let x = ins b "load %s, ptr %s" t addr in
      match conv with
      | `Same -> x
      | `Fext -> ins b "fpext float %s to double" x
      | `Sint ->
          tag_int b (if String.equal t "iW" then x else ins b "sext %s %s to iW" t x)
      | `Uint -> tag_int b (ins b "zext %s %s to iW" t x)
    else
      let x = Option.get stored in
      let x =
        match conv with
        | `Same -> x
        | `Fext -> ins b "fptrunc double %s to float" x
        | `Sint | `Uint ->
            let u = untag b x in
            if String.equal t "iW" then u else ins b "trunc iW %s to %s" u t
      in
      emitf b "store %s %s, ptr %s" t x addr;
      val_unit
  in
  let fast_label = current_label b in
  emitf b "br label %%%s" join;
  switch_to b slow;
  let res = ccall ctx traps name vals in
  let slow_result = if get then convert ctx ~from:Val ~into:r res else val_unit in
  let slow_label = current_label b in
  emitf b "br label %%%s" join;
  switch_to b join;
  let rr = if get then r else Val in
  ( rr
  , ins
      b
      "phi %s [ %s, %%%s ], [ %s, %%%s ]"
      (lltype rr)
      fast_result
      fast_label
      slow_result
      slow_label )

(* One-dimensional bigarrays of an unknown kind: a switch on the kind of
   the bigarrays of C layout, which LLVM can move out of loops (the
   structure of a bigarray does not change) *)
let bigarray_generic_access ctx traps name (args : arg list) =
  let b = ctx.b in
  let get = Char.equal name.[8] 'g' in
  let vals = List.map args ~f:(fun a -> a.get Val) in
  let v = List.hd vals in
  let field i =
    ins
      b
      "getelementptr inbounds i8, ptr addrspace(1) %s, iW %d"
      v
      (word_size () * (1 + i))
  in
  let load i = ins b "load iW, ptr addrspace(1) %s, %s" (field i) tbaa_bigarray in
  let data = ins b "load ptr, ptr addrspace(1) %s, %s" (field 0) tbaa_bigarray in
  let i = untag b ((List.nth args 1).get Tag) in
  let ok =
    ins
      b
      "and i1 %s, %s"
      (ins b "icmp eq iW %s, 1" (load 1))
      (ins b "icmp ult iW %s, %s" i (load 4))
  in
  let kind = ins b "and iW %s, 511" (load 2) in
  let dispatch = fresh_label b "B"
  and slow = fresh_label b "B"
  and join = fresh_label b "B" in
  emitf b "br i1 %s, label %%%s, label %%%s, %s" ok dispatch slow likely;
  let kinds =
    [ 0, "float"; 1, "double"; 2, "i8"; 3, "i8"; 4, "i16"; 5, "i16"; 8, "iW"; 12, "i8" ]
  in
  let cases = List.map kinds ~f:(fun (k, t) -> k, t, fresh_label b "B") in
  switch_to b dispatch;
  emitf
    b
    "switch iW %s, label %%%s [ %s ]"
    kind
    slow
    (String.concat
       ~sep:" "
       (List.map cases ~f:(fun (k, _, l) -> Printf.sprintf "iW %d, label %%%s" k l)));
  let results =
    List.map cases ~f:(fun (k, t, l) ->
        switch_to b l;
        let addr = ins b "getelementptr %s, ptr %s, iW %s" t data i in
        let float = k <= 1 in
        let signed = k = 2 || k = 4 || k = 8 in
        let r =
          if get
          then
            let x = ins b "load %s, ptr %s" t addr in
            if float
            then box_double ctx (if k = 0 then ins b "fpext float %s to double" x else x)
            else
              of_int
                b
                (tag_int
                   b
                   (if String.equal t "iW"
                    then x
                    else ins b "%s %s %s to iW" (if signed then "sext" else "zext") t x))
          else
            let y = List.nth vals 2 in
            let x =
              if float
              then
                let d = convert ctx ~from:Val ~into:Dbl y in
                if k = 0 then ins b "fptrunc double %s to float" d else d
              else
                let u = untag b (to_int b y) in
                if String.equal t "iW" then u else ins b "trunc iW %s to %s" u t
            in
            emitf b "store %s %s, ptr %s" t x addr;
            val_unit
        in
        let l = current_label b in
        emitf b "br label %%%s" join;
        r, l)
  in
  switch_to b slow;
  let res = ccall ctx traps name vals in
  let slow_result = if get then res else val_unit in
  let slow_label = current_label b in
  emitf b "br label %%%s" join;
  switch_to b join;
  ( Val
  , ins
      b
      "phi ptr addrspace(1) %s"
      (String.concat
         ~sep:", "
         (List.map ((slow_result, slow_label) :: results) ~f:(fun (r, l) ->
              Printf.sprintf "[ %s, %%%s ]" r l))) )

(* The effect handlers of the runtime of llvm_of_ocaml (fiber.c is
   replaced) *)
let fiber_primitives =
  [ "caml_continuation_use_noexc"; "caml_continuation_use_and_update_handler_noexc" ]

let noraise_primitives =
  List.fold_left fiber_primitives ~init:C_primitives.noraise_primitives ~f:(fun s p ->
      StringSet.add p s)

let nogc_primitives =
  List.fold_left fiber_primitives ~init:C_primitives.nogc_primitives ~f:(fun s p ->
      StringSet.add p s)

let float_binops =
  [ "caml_add_float", "fadd"
  ; "caml_sub_float", "fsub"
  ; "caml_mul_float", "fmul"
  ; "caml_div_float", "fdiv"
  ]

let float_comparisons =
  [ "caml_eq_float", "oeq"
  ; "caml_neq_float", "une"
  ; "caml_lt_float", "olt"
  ; "caml_le_float", "ole"
  ; "caml_gt_float", "ogt"
  ; "caml_ge_float", "oge"
  ]

(* Float functions: LLVM intrinsics, or functions of the C library *)
let float_functions =
  [ "caml_sqrt_float", "llvm.sqrt.f64"
  ; "caml_exp_float", "exp"
  ; "caml_log_float", "log"
  ; "caml_sin_float", "sin"
  ; "caml_cos_float", "cos"
  ; "caml_tan_float", "tan"
  ; "caml_asin_float", "asin"
  ; "caml_acos_float", "acos"
  ; "caml_atan_float", "atan"
  ; "caml_floor_float", "llvm.floor.f64"
  ; "caml_ceil_float", "llvm.ceil.f64"
  ; "caml_abs_float", "llvm.fabs.f64"
  ; "caml_trunc_float", "llvm.trunc.f64"
  ; "caml_round_float", "llvm.round.f64"
  ; "caml_exp2_float", "exp2"
  ; "caml_expm1_float", "expm1"
  ; "caml_log10_float", "log10"
  ; "caml_log2_float", "log2"
  ; "caml_log1p_float", "log1p"
  ; "caml_cbrt_float", "cbrt"
  ; "caml_sinh_float", "sinh"
  ; "caml_cosh_float", "cosh"
  ; "caml_tanh_float", "tanh"
  ; "caml_asinh_float", "asinh"
  ; "caml_acosh_float", "acosh"
  ; "caml_atanh_float", "atanh"
  ; "caml_erf_float", "erf"
  ; "caml_erfc_float", "erfc"
  ; "caml_atan2_float", "atan2"
  ; "caml_hypot_float", "hypot"
  ; "caml_power_float", "pow"
  ; "caml_fmod_float", "fmod"
  ; "caml_copysign_float", "llvm.copysign.f64"
  ; "caml_nextafter_float", "nextafter"
  ; "caml_fma_float", "llvm.fma.f64"
  ]

let boxed_ints = [ "int64", I64; "int32", I32; "nativeint", Nat ]

let bits r =
  match r with
  | I32 -> 32
  | I64 -> 64
  | Nat | Tag -> 8 * word_size ()
  | Val | Dbl -> assert false

(* The integer [v] of [from] bits on [into] bits *)
let resize b ~signed ~from ~into v =
  if from = into
  then v
  else if from > into
  then ins b "trunc i%d %s to i%d" from v into
  else ins b "%s i%d %s to i%d" (if signed then "sext" else "zext") from v into

let assoc k l =
  List.find_map l ~f:(fun (k', v) -> if String.equal k k' then Some v else None)

let int_binops =
  [ "add", "add"; "sub", "sub"; "mul", "mul"; "and", "and"; "or", "or"; "xor", "xor" ]

let comparison_operator name =
  match name with
  | "caml_equal" -> Some `Eq
  | "caml_notequal" -> Some `Ne
  | "caml_lessthan" -> Some `Lt
  | "caml_lessequal" -> Some `Le
  | "caml_greaterthan" -> Some `Gt
  | "caml_greaterequal" -> Some `Ge
  | "caml_compare" -> Some `Compare
  | _ -> None

let icmp_op op =
  match op with
  | `Eq -> "eq"
  | `Ne -> "ne"
  | `Lt -> "slt"
  | `Le -> "sle"
  | `Gt -> "sgt"
  | `Ge -> "sge"

let fcmp_op op =
  match op with
  | `Eq -> "oeq"
  | `Ne -> "une"
  | `Lt -> "olt"
  | `Le -> "ole"
  | `Gt -> "ogt"
  | `Ge -> "oge"

(* compare on numbers of the representation [r] *)
let compare_numbers ctx r a b =
  match r with
  | Dbl ->
      (* As caml_float_compare: nan is equal to itself and less than any
         other float *)
      let i c = ins ctx.b "zext i1 %s to iW" c in
      let gt = i (ins ctx.b "fcmp ogt double %s, %s" a b) in
      let lt = i (ins ctx.b "fcmp olt double %s, %s" a b) in
      let ea = i (ins ctx.b "fcmp oeq double %s, %s" a a) in
      let eb = i (ins ctx.b "fcmp oeq double %s, %s" b b) in
      tag_int
        ctx.b
        (ins
           ctx.b
           "sub iW %s, %s"
           (ins ctx.b "add iW %s, %s" (ins ctx.b "sub iW %s, %s" gt lt) ea)
           eb)
  | _ ->
      let t = lltype r in
      let gt = ins ctx.b "zext i1 %s to iW" (ins ctx.b "icmp sgt %s %s, %s" t a b) in
      let lt = ins ctx.b "zext i1 %s to iW" (ins ctx.b "icmp slt %s %s, %s" t a b) in
      tag_int ctx.b (ins ctx.b "sub iW %s, %s" gt lt)

let shift_count ctx r b =
  let n = untag ctx.b b in
  let n = ins ctx.b "and iW %s, %d" n (bits r - 1) in
  resize ctx.b ~signed:false ~from:(bits Tag) ~into:(bits r) n

let number_of_typ (t : Typing.typ) =
  match t with
  | Number (Float, _) -> Some Dbl
  | Number (Int64, _) -> Some I64
  | Number (Int32, _) -> Some I32
  | Number (Nativeint, _) -> Some Nat
  | _ -> None

(* A call of a primitive declared [@@noalloc], as in native code *)
let native_call ctx name args res =
  let b = ctx.b in
  let args =
    List.map args ~f:(fun ((r : Ll_target.native_repr), (a : arg)) ->
        match r with
        | Value -> vt, a.get Val
        | Float -> "double", a.get Dbl
        | Int64 -> "i64", a.get I64
        | Int32 -> "i32", a.get I32
        | Nativeint -> iw, a.get Nat
        | Untagged -> iw, untag b (a.get Tag))
  in
  let r =
    match (res : Ll_target.native_repr) with
    | Value -> Val
    | Float -> Dbl
    | Int64 -> I64
    | Int32 -> I32
    | Nativeint | Untagged -> Nat
  in
  Ll_data.declare
    ctx.p.out
    name
    (Printf.sprintf
       "declare %s @%s(%s)"
       (lltype r)
       name
       (String.concat ~sep:", " (List.map args ~f:fst)));
  let v = ins b "call %s @%s(%s) %s" (lltype r) name (args_text args) leaf in
  match res with
  | Untagged -> Tag, tag_int b v
  | _ -> r, v

(* The translation of a primitive: its representation and value *)
let primitive ctx traps name (args : arg list) : repr * string =
  let n = List.length args in
  let arg r i = (List.nth args i).get r in
  let lookup l =
    List.find_map l ~f:(fun (n, op) -> if String.equal n name then Some op else None)
  in
  let b = ctx.b in
  let int_op f =
    let a = arg Tag 0 in
    let c = if n > 1 then arg Tag 1 else "" in
    Tag, f a c
  in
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
  match lookup float_binops, lookup float_comparisons, lookup float_functions with
  | Some op, _, _ when n = 2 -> Dbl, ins b "%s double %s, %s" op (arg Dbl 0) (arg Dbl 1)
  | _, Some op, _ when n = 2 ->
      Tag, bool_of_i1 b (ins b "fcmp %s double %s, %s" op (arg Dbl 0) (arg Dbl 1))
  | _, _, Some f ->
      let args = List.init ~len:n ~f:(fun i -> "double " ^ arg Dbl i) in
      Ll_data.declare
        ctx.p.out
        f
        (Printf.sprintf
           "declare double @%s(%s) #3"
           f
           (String.concat ~sep:", " (List.map args ~f:(fun _ -> "double"))));
      Dbl, ins b "call double @%s(%s) %s" f (String.concat ~sep:", " args) leaf
  | _ -> (
      let specialized =
        match comparison_operator name, args with
        | Some op, [ a; c ] -> (
            match a.typ, c.typ with
            | Int _, Int _ -> Some (op, Tag)
            | Number (k, _), Number (k', _) when Poly.equal k k' -> (
                match number_of_typ a.typ with
                | Some r -> Some (op, r)
                | None -> None)
            | _ -> None)
        | _ -> None
      in
      match specialized, boxed_int_op with
      | Some (`Compare, r), _ -> Tag, compare_numbers ctx r (arg r 0) (arg r 1)
      | Some (((`Eq | `Ne | `Lt | `Le | `Gt | `Ge) as op), r), _ ->
          ( Tag
          , bool_of_i1
              b
              (match r with
              | Dbl -> ins b "fcmp %s double %s, %s" (fcmp_op op) (arg r 0) (arg r 1)
              | _ -> ins b "icmp %s %s %s, %s" (icmp_op op) (lltype r) (arg r 0) (arg r 1))
          )
      | None, Some (r, op) when n = 2 && Option.is_some (assoc op int_binops) ->
          ( r
          , ins
              b
              "%s %s %s, %s"
              (Option.get (assoc op int_binops))
              (lltype r)
              (arg r 0)
              (arg r 1) )
      | None, Some (r, (("div" | "mod") as op)) when n = 2 ->
          let x = arg r 0 and y = arg r 1 in
          let t = lltype r in
          guard ctx traps (ins b "icmp eq %s %s, 0" t y) "camll_raise_zero_divide";
          (* The quotient of the smallest integer by -1 is itself, its
             remainder 0, as in the runtime *)
          let m1 = ins b "icmp eq %s %s, -1" t y in
          let y' = ins b "select i1 %s, %s 1, %s %s" m1 t t y in
          if String.equal op "div"
          then
            let q = ins b "sdiv %s %s, %s" t x y' in
            r, ins b "select i1 %s, %s %s, %s %s" m1 t (ins b "sub %s 0, %s" t x) t q
          else
            let q = ins b "srem %s %s, %s" t x y' in
            r, ins b "select i1 %s, %s 0, %s %s" m1 t t q
      | None, Some (r, "neg") when n = 1 -> r, ins b "sub %s 0, %s" (lltype r) (arg r 0)
      | None, Some (r, "shift_left") when n = 2 ->
          r, ins b "shl %s %s, %s" (lltype r) (arg r 0) (shift_count ctx r (arg Tag 1))
      | None, Some (r, "shift_right") when n = 2 ->
          r, ins b "ashr %s %s, %s" (lltype r) (arg r 0) (shift_count ctx r (arg Tag 1))
      | None, Some (r, "shift_right_unsigned") when n = 2 ->
          r, ins b "lshr %s %s, %s" (lltype r) (arg r 0) (shift_count ctx r (arg Tag 1))
      | None, Some (r, "of_int") when n = 1 ->
          let i = untag b (arg Tag 0) in
          r, resize b ~signed:true ~from:(bits Tag) ~into:(bits r) i
      | None, Some (r, "to_int") when n = 1 ->
          let i = arg r 0 in
          Tag, tag_int b (resize b ~signed:true ~from:(bits r) ~into:(bits Tag) i)
      | None, Some (r, "of_float") when n = 1 ->
          ( r
          , ins
              b
              "freeze %s %s"
              (lltype r)
              (ins b "fptosi double %s to %s" (arg Dbl 0) (lltype r)) )
      | None, Some (r, "to_float") when n = 1 ->
          Dbl, ins b "sitofp %s %s to double" (lltype r) (arg r 0)
      | None, Some (r, "compare") when n = 2 ->
          Tag, compare_numbers ctx r (arg r 0) (arg r 1)
      | None, Some (r, conv)
        when n = 1
             && String.length conv > 3
             && Option.is_some
                  (assoc
                     (String.sub conv ~pos:3 ~len:(String.length conv - 3))
                     boxed_ints) -> (
          let other =
            Option.get
              (assoc (String.sub conv ~pos:3 ~len:(String.length conv - 3)) boxed_ints)
          in
          let cv from into v =
            resize b ~signed:true ~from:(bits from) ~into:(bits into) v
          in
          match String.sub conv ~pos:0 ~len:3 with
          | "of_" -> r, cv other r (arg other 0)
          | "to_" -> other, cv r other (arg r 0)
          | _ -> assert false)
      | None, Some (r, "bswap") when n = 1 ->
          let t = lltype r in
          r, ins b "call %s @llvm.bswap.%s(%s %s)" t t t (arg r 0)
      | None, Some (I64, "bits_of_float") when n = 1 ->
          I64, ins b "bitcast double %s to i64" (arg Dbl 0)
      | None, Some (I64, "float_of_bits") when n = 1 ->
          Dbl, ins b "bitcast i64 %s to double" (arg I64 0)
      | _ -> (
          match name, n with
          | "caml_bswap16", 1 ->
              let i = ins b "trunc iW %s to i16" (untag b (arg Tag 0)) in
              ( Tag
              , tag_int
                  b
                  (ins b "zext i16 %s to iW" (ins b "call i16 @llvm.bswap.i16(i16 %s)" i))
              )
          | "caml_neg_float", 1 -> Dbl, ins b "fneg double %s" (arg Dbl 0)
          | "caml_gc_minor_words", 1 ->
              (* The unboxed version of the native runtime *)
              Ll_data.declare
                ctx.p.out
                "caml_gc_minor_words_unboxed"
                "declare double @caml_gc_minor_words_unboxed()";
              Dbl, ins b "call double @caml_gc_minor_words_unboxed() %s" leaf
          | "caml_float_of_int", 1 ->
              Dbl, ins b "sitofp iW %s to double" (untag b (arg Tag 0))
          | "caml_int_of_float", 1 ->
              ( Tag
              , tag_int
                  b
                  (ins b "freeze iW %s" (ins b "fptosi double %s to iW" (arg Dbl 0))) )
          | "caml_float_compare", 2 ->
              Tag, compare_numbers ctx Dbl (arg Dbl 0) (arg Dbl 1)
          | "caml_floatarray_unsafe_get", 2 ->
              let a = arg Val 0 in
              let i = untag b (arg Tag 1) in
              ( Dbl
              , ins
                  b
                  "load double, ptr addrspace(1) %s"
                  (ins b "getelementptr double, ptr addrspace(1) %s, iW %s" a i) )
          | "caml_floatarray_unsafe_set", 3 ->
              let a = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let d = arg Dbl 2 in
              emitf
                b
                "store double %s, ptr addrspace(1) %s"
                d
                (ins b "getelementptr double, ptr addrspace(1) %s, iW %s" a i);
              Val, val_unit
          | ( ( "caml_string_get32"
              | "caml_bytes_get32"
              | "caml_string_get64"
              | "caml_bytes_get64" )
            , 2 ) ->
              let w = if Char.equal name.[String.length name - 1] '2' then 4 else 8 in
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              bytes_access_check ctx traps s i w;
              let r = if w = 4 then I32 else I64 in
              ( r
              , ins
                  b
                  "load %s, ptr addrspace(1) %s, align 1"
                  (lltype r)
                  (byte_addr ctx s i) )
          | ("caml_bytes_set32" | "caml_bytes_set64"), 3 ->
              let w = if Char.equal name.[String.length name - 1] '2' then 4 else 8 in
              let r = if w = 4 then I32 else I64 in
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let v = arg r 2 in
              bytes_access_check ctx traps s i w;
              emitf
                b
                "store %s %s, ptr addrspace(1) %s, align 1"
                (lltype r)
                v
                (byte_addr ctx s i);
              Val, val_unit
          | ("caml_string_get16" | "caml_bytes_get16"), 2 ->
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              bytes_access_check ctx traps s i 2;
              let v =
                ins b "load i16, ptr addrspace(1) %s, align 1" (byte_addr ctx s i)
              in
              Tag, tag_int b (ins b "zext i16 %s to iW" v)
          | "caml_bytes_set16", 3 ->
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let v = ins b "trunc iW %s to i16" (untag b (arg Tag 2)) in
              bytes_access_check ctx traps s i 2;
              emitf b "store i16 %s, ptr addrspace(1) %s, align 1" v (byte_addr ctx s i);
              Val, val_unit
          | ( ( "caml_ba_get_1"
              | "caml_ba_get_2"
              | "caml_ba_get_3"
              | "caml_ba_set_1"
              | "caml_ba_set_2"
              | "caml_ba_set_3" )
            , _ )
            when Option.is_some (Typing.specialized_bigarray (List.hd args).typ) ->
              bigarray_access
                ctx
                traps
                name
                args
                (Option.get (Typing.specialized_bigarray (List.hd args).typ))
          | ("caml_ba_get_1" | "caml_ba_set_1"), _ ->
              bigarray_generic_access ctx traps name args
          | ("caml_ba_dim_1" | "caml_ba_dim_2" | "caml_ba_dim_3"), 1 ->
              let d = Char.code name.[String.length name - 1] - Char.code '1' in
              let v = arg Val 0 in
              let field i =
                ins
                  b
                  "getelementptr inbounds i8, ptr addrspace(1) %s, iW %d"
                  v
                  (word_size () * (1 + i))
              in
              let nd = ins b "load iW, ptr addrspace(1) %s, %s" (field 1) tbaa_bigarray in
              let fast = fresh_label b "B"
              and slow = fresh_label b "B"
              and join = fresh_label b "B" in
              emitf
                b
                "br i1 %s, label %%%s, label %%%s, %s"
                (ins b "icmp sgt iW %s, %d" nd d)
                fast
                slow
                likely;
              switch_to b fast;
              let x =
                tag_int
                  b
                  (ins b "load iW, ptr addrspace(1) %s, %s" (field (4 + d)) tbaa_bigarray)
              in
              let fl = current_label b in
              emitf b "br label %%%s" join;
              switch_to b slow;
              let y = to_int b (ccall ctx traps name [ v ]) in
              let sl = current_label b in
              emitf b "br label %%%s" join;
              switch_to b join;
              Tag, ins b "phi iW [ %s, %%%s ], [ %s, %%%s ]" x fl y sl
          | "%identity", 1 -> Val, arg Val 0
          | ("caml_bytes_of_string" | "caml_string_of_bytes"), 1 -> Val, arg Val 0
          | "%int_add", 2 ->
              int_op (fun a c -> ins b "sub iW %s, 1" (ins b "add iW %s, %s" a c))
          | "%int_sub", 2 ->
              int_op (fun a c -> ins b "add iW %s, 1" (ins b "sub iW %s, %s" a c))
          | ("%int_mul" | "%direct_int_mul"), 2 ->
              int_op (fun a c ->
                  ins
                    b
                    "add iW %s, 1"
                    (ins b "mul iW %s, %s" (ins b "sub iW %s, 1" a) (untag b c)))
          | "%int_neg", 1 -> int_op (fun a _ -> ins b "sub iW 2, %s" a)
          | "%int_and", 2 -> int_op (fun a c -> ins b "and iW %s, %s" a c)
          | "%int_or", 2 -> int_op (fun a c -> ins b "or iW %s, %s" a c)
          | "%int_xor", 2 ->
              int_op (fun a c -> ins b "or iW %s, 1" (ins b "xor iW %s, %s" a c))
          | "%int_lsl", 2 ->
              int_op (fun a c ->
                  ins
                    b
                    "add iW %s, 1"
                    (ins
                       b
                       "shl iW %s, %s"
                       (ins b "sub iW %s, 1" a)
                       (shift_count ctx Tag c)))
          | "%int_lsr", 2 ->
              int_op (fun a c ->
                  ins b "or iW %s, 1" (ins b "lshr iW %s, %s" a (shift_count ctx Tag c)))
          | "%int_asr", 2 ->
              int_op (fun a c ->
                  ins b "or iW %s, 1" (ins b "ashr iW %s, %s" a (shift_count ctx Tag c)))
          | ("%direct_int_div" | "%direct_int_mod" | "%int_div" | "%int_mod"), 2 ->
              let a = arg Tag 0 and c = arg Tag 1 in
              if String.length name > 5 && Char.equal name.[1] 'i'
              then guard ctx traps (ins b "icmp eq iW %s, 1" c) "camll_raise_zero_divide";
              (* The quotient is representable: the arguments have one bit
                 less than iW *)
              let op =
                if Char.equal name.[String.length name - 1] 'v' then "sdiv" else "srem"
              in
              Tag, tag_int b (ins b "%s iW %s, %s" op (untag b a) (untag b c))
          | "caml_int_compare", 2 -> Tag, compare_numbers ctx Tag (arg Tag 0) (arg Tag 1)
          | "%direct_obj_tag", 1 -> Tag, tag_int b (tag b (arg Val 0))
          | ("caml_ml_string_length" | "caml_ml_bytes_length"), 1 ->
              Tag, tag_int b (string_length ctx (arg Val 0))
          | ("caml_string_unsafe_get" | "caml_bytes_unsafe_get"), 2 ->
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              ( Tag
              , tag_int
                  b
                  (ins
                     b
                     "zext i8 %s to iW"
                     (ins b "load i8, ptr addrspace(1) %s" (byte_addr ctx s i))) )
          | ("caml_string_unsafe_set" | "caml_bytes_unsafe_set"), 3 ->
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let c = ins b "trunc iW %s to i8" (untag b (arg Tag 2)) in
              emitf b "store i8 %s, ptr addrspace(1) %s" c (byte_addr ctx s i);
              Val, val_unit
          | ("caml_string_get" | "caml_bytes_get"), 2 ->
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              bound_check ctx traps i (string_length ctx s);
              ( Tag
              , tag_int
                  b
                  (ins
                     b
                     "zext i8 %s to iW"
                     (ins b "load i8, ptr addrspace(1) %s" (byte_addr ctx s i))) )
          | ("caml_string_set" | "caml_bytes_set"), 3 ->
              let s = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let c = ins b "trunc iW %s to i8" (untag b (arg Tag 2)) in
              bound_check ctx traps i (string_length ctx s);
              emitf b "store i8 %s, ptr addrspace(1) %s" c (byte_addr ctx s i);
              Val, val_unit
          | ("caml_check_bound" | "caml_check_bound_float" | "caml_check_bound_gen"), 2 ->
              let a = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let len =
                match name with
                | "caml_check_bound" -> wosize b a
                | "caml_check_bound_float" -> float_array_length b a
                | _ -> array_length b a
              in
              bound_check ctx traps i len;
              Val, a
          | "caml_array_unsafe_get", 2 ->
              let a = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let isf = ins b "icmp eq iW %s, %d" (tag b a) Obj.double_array_tag in
              let lf = fresh_label b "F"
              and lv = fresh_label b "V"
              and j = fresh_label b "J" in
              emitf b "br i1 %s, label %%%s, label %%%s" isf lf lv;
              switch_to b lf;
              let d =
                ins
                  b
                  "load double, ptr addrspace(1) %s"
                  (ins b "getelementptr double, ptr addrspace(1) %s, iW %s" a i)
              in
              let boxed = box_double ctx d in
              let lf' = current_label b in
              emitf b "br label %%%s" j;
              switch_to b lv;
              let v =
                ins
                  b
                  "load ptr addrspace(1), ptr addrspace(1) %s"
                  (ins b "getelementptr ptr addrspace(1), ptr addrspace(1) %s, iW %s" a i)
              in
              emitf b "br label %%%s" j;
              switch_to b j;
              Val, ins b "phi ptr addrspace(1) [ %s, %%%s ], [ %s, %%%s ]" boxed lf' v lv
          | "caml_array_unsafe_set_addr", 3 ->
              let a = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let v = arg Val 2 in
              emitf
                b
                "call void @camll_modify_field(ptr addrspace(1) %s, ptr addrspace(1) %s) \
                 %s"
                (ins b "getelementptr ptr addrspace(1), ptr addrspace(1) %s, iW %s" a i)
                v
                leaf;
              Val, val_unit
          | "caml_string_concat", 2 ->
              ( Val
              , c_call ctx ~gc:true "camll_string_concat" (vals [ arg Val 0; arg Val 1 ])
              )
          | "caml_format_int", 2 ->
              Val, checked ctx traps ~gc:true "camll_format_int" [ arg Val 0; arg Val 1 ]
          | "caml_create_bytes", 1 ->
              Val, checked ctx traps ~gc:true "camll_create_bytes" [ arg Val 0 ]
          | "caml_int_of_string", 1 ->
              Val, checked ctx traps ~gc:true "camll_int_of_string" [ arg Val 0 ]
          | ( ( "caml_compare"
              | "caml_equal"
              | "caml_notequal"
              | "caml_lessthan"
              | "caml_lessequal"
              | "caml_greaterthan"
              | "caml_greaterequal" )
            , 2 ) ->
              ( Val
              , checked
                  ctx
                  traps
                  ~gc:true
                  ("camll_" ^ String.sub name ~pos:5 ~len:(String.length name - 5))
                  [ arg Val 0; arg Val 1 ] )
          | "caml_register_global", _ -> Val, val_unit
          | "caml_register_global_predef", _ -> Val, val_unit
          | "caml_get_global_predef", 1 ->
              let exn =
                match (List.hd args).const with
                | Some (String s | NativeString (Byte s | Utf (Utf8 s))) -> s
                | _ -> failwith "llvm_of_ocaml: caml_get_global_predef"
              in
              let rec index i =
                if i = Array.length Runtimedef.builtin_exceptions
                then failwith (Printf.sprintf "llvm_of_ocaml: unknown exception %s" exn)
                else if String.equal Runtimedef.builtin_exceptions.(i) exn
                then i
                else index (i + 1)
              in
              let gd = ins b "load ptr addrspace(1), ptr @caml_global_data" in
              Val, load_field b gd (index 0)
          | "caml_register_global_by_index", 2 ->
              let v = arg Val 0 in
              let i = untag b (arg Tag 1) in
              let gd = ins b "load ptr addrspace(1), ptr @caml_global_data" in
              emitf
                b
                "call void @caml_modify(ptr addrspace(1) %s, ptr addrspace(1) %s) %s"
                (ins b "getelementptr ptr addrspace(1), ptr addrspace(1) %s, iW %s" gd i)
                v
                leaf;
              Val, val_unit
          | "caml_get_global_data", 0 ->
              Val, ins b "load ptr addrspace(1), ptr @caml_global_data"
          | "caml_oo_cache_id", 0 -> Val, c_call ctx ~gc:false "camll_oo_cache_id" []
          | "caml_get_cached_method", 3 ->
              (* The cache (a word, whose address tagged is [cache_id]) holds
                 the offset of the method in the table of the object, tried
                 first *)
              let obj = arg Val 0 and tg = arg Val 1 and cache = arg Tag 2 in
              let meths = load_field b obj 0 in
              let cp = ins b "inttoptr iW %s to ptr" (ins b "sub iW %s, 1" cache) in
              let ofs =
                ins
                  b
                  "and iW %s, %s"
                  (ins b "load atomic iW, ptr %s monotonic, align %d" cp (word_size ()))
                  (ins b "load iW, ptr addrspace(1) %s" (field_addr b meths 1))
              in
              let at i =
                ins
                  b
                  "getelementptr i8, ptr addrspace(1) %s, iW %s"
                  (field_addr b meths i)
                  ofs
              in
              let t = ins b "load ptr addrspace(1), ptr addrspace(1) %s" (at 3) in
              let hit = fresh_label b "M"
              and miss = fresh_label b "M"
              and join = fresh_label b "M" in
              emitf
                b
                "br i1 %s, label %%%s, label %%%s, %s"
                (ins b "icmp eq ptr addrspace(1) %s, %s" t tg)
                hit
                miss
                likely;
              switch_to b hit;
              let m1 = ins b "load ptr addrspace(1), ptr addrspace(1) %s" (at 2) in
              emitf b "br label %%%s" join;
              switch_to b miss;
              let m2 =
                c_call
                  ctx
                  ~gc:false
                  "camll_get_cached_method"
                  (vals [ obj; tg; arg Val 2 ])
              in
              let ml = current_label b in
              emitf b "br label %%%s" join;
              switch_to b join;
              Val, ins b "phi ptr addrspace(1) [ %s, %%%s ], [ %s, %%%s ]" m1 hit m2 ml
          | ("%with_stack" | "%with_stack_bind"), _ ->
              failwith (Printf.sprintf "llvm_of_ocaml: unsupported primitive %s" name)
          | "caml_alloc_stack", 3 ->
              ( Val
              , checked
                  ctx
                  traps
                  ~gc:false
                  "camll_alloc_stack"
                  [ arg Val 0; arg Val 1; arg Val 2 ] )
          | "caml_alloc_dummy_function", 2 ->
              Val, ccall ctx traps "camll_alloc_dummy_function" [ arg Val 0; arg Val 1 ]
          | "caml_ml_gc_ramp_up", 1 ->
              Val, ccall ctx traps "camll_ml_gc_ramp_up" [ arg Val 0 ]
          | "caml_domain_spawn", 2 ->
              Val, ccall ctx traps "camll_domain_spawn" [ arg Val 0; arg Val 1 ]
          | _ -> (
              if String.length name > 0 && Char.equal name.[0] '%'
              then
                failwith (Printf.sprintf "llvm_of_ocaml: unsupported primitive %s" name);
              let vs = List.map args ~f:(fun a -> a.get Val) in
              match StringMap.find_opt name !Ll_target.noalloc_primitives with
              | Some (native, reprs, res) when List.length reprs = n ->
                  native_call ctx native (List.combine reprs args) res
              | _ ->
                  if StringSet.mem name noraise_primitives && n <= 5
                  then (
                    declare_prim ctx name n;
                    ( Val
                    , c_call
                        ctx
                        ~gc:(not (StringSet.mem name nogc_primitives))
                        name
                        (vals vs) ))
                  else Val, ccall ctx traps name vs)))

let simple_prim ctx p args =
  let b = ctx.b in
  match p, args with
  | Vectlength _, [ a ] -> Tag, tag_int b (array_length b (a.get Val))
  | Array_get _, [ a; i ] ->
      let a = a.get Val in
      let i = untag b (i.get Tag) in
      ( Val
      , ins
          b
          "load ptr addrspace(1), ptr addrspace(1) %s"
          (ins b "getelementptr ptr addrspace(1), ptr addrspace(1) %s, iW %s" a i) )
  | Not, [ a ] -> Tag, bool_of_i1 b (ins b "icmp eq iW %s, 1" (a.get Tag))
  | IsInt _, [ a ] ->
      Tag, bool_of_i1 b (ins b "icmp ne iW %s, 0" (ins b "and iW %s, 1" (a.get Tag)))
  | (Eq _ | Neq _), [ x; y ] ->
      (* Values are compared as pointers: their integers may be computed
         before a GC (and merged by LLVM) and compared after *)
      let op =
        match p with
        | Eq _ -> "eq"
        | _ -> "ne"
      in
      let both_ints =
        match x.typ, y.typ with
        | Int _, Int _ -> true
        | _ -> false
      in
      if both_ints
      then Tag, bool_of_i1 b (ins b "icmp %s iW %s, %s" op (x.get Tag) (y.get Tag))
      else
        ( Tag
        , bool_of_i1
            b
            (ins b "icmp %s ptr addrspace(1) %s, %s" op (x.get Val) (y.get Val)) )
  | Lt, [ x; y ] -> Tag, bool_of_i1 b (ins b "icmp slt iW %s, %s" (x.get Tag) (y.get Tag))
  | Le, [ x; y ] -> Tag, bool_of_i1 b (ins b "icmp sle iW %s, %s" (x.get Tag) (y.get Tag))
  | Ult, [ x; y ] ->
      Tag, bool_of_i1 b (ins b "icmp ult iW %s, %s" (x.get Tag) (y.get Tag))
  | _ -> assert false
