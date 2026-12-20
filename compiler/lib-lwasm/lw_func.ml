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
open! C_repr
open! C_translate
open! C_frame
open! C_function
open! Lw_wasm
open! Lw_rt

type static_value =
  | S_word of Lw_data.word
  | S_atom of int

type mctx =
  { m : Lw_wasm.t
  ; data : Lw_data.t
  ; out : C_output.output
  ; statics : static_value Var.Hashtbl.t
  ; global_offsets : int Var.Hashtbl.t
  }

let module_env mc = { m = mc.m; locals = { next = 0; types = [] } }

let fun_name mc f = C_output.fun_name mc.out f

let fun_ptr mc name = Lw_data.word_code mc.data (Lw_data.W_fun name)

let value_type n = { params = List.init ~len:n ~f:(fun _ -> I32); results = [ I32 ] }

let fun_type mc f =
  { params =
      List.map (Var.Hashtbl.find mc.out.fun_reprs f) ~f:wasm_type @ [ I32 ]
  ; results = [ wasm_type (Var.Hashtbl.find mc.out.fun_returns f) ]
  }

let load_of r =
  match r with
  | Value | Unboxed_int32 | Unboxed_nativeint -> I32_load
  | Double -> F64_load
  | Unboxed_int64 -> I64_load

let store_of r =
  match r with
  | Value | Unboxed_int32 | Unboxed_nativeint -> I32_store
  | Double -> F64_store
  | Unboxed_int64 -> I64_store

let atom env tag = [ i32 tag ] @ call env "caml_atom" [ I32 ] [ I32 ]

let segment_thunk mc ret args =
  let name =
    Printf.sprintf
      "camlc_s_%c_%s"
      (repr_letter ret)
      (String.concat ~sep:"" (List.map args ~f:(fun r -> String.make 1 (repr_letter r))))
  in
  if not (has_func mc.m name)
  then (
    let env = module_env mc in
    add_func
      mc.m
      { f_name = name
      ; f_type = { params = []; results = [] }
      ; f_locals = []
      ; f_body =
          thread env
          @ List.concat
              (List.mapi args ~f:(fun i r ->
                   thread env @ [ Load (load_of r, seg_offset (i + 1)) ]))
          @ thread env
          @ [ Load (I32_load, seg_fn_offset)
            ; Call_indirect
                { params = List.map args ~f:wasm_type; results = [ wasm_type ret ] }
            ; Store (store_of ret, seg_offset 0)
            ]
      });
  name

type st =
  { mc : mctx
  ; c : fctx
  ; e : Lw_rt.env
  ; vars : int Var.Hashtbl.t
  ; fp : int
  ; bx : int
  ; r : int
  ; b : int
  ; frame_size : int
  ; mutable push : instr list
  }

let local st x =
  match Var.Hashtbl.find_opt st.vars x with
  | Some i -> i
  | None -> failwith (Format.asprintf "c_of_ocaml: no local for %a" Var.print x)

let static_code st x =
  match Var.Hashtbl.find_opt st.mc.statics x with
  | Some (S_word w) -> Lw_data.word_code st.mc.data w
  | Some (S_atom tag) -> atom st.e tag
  | None -> failwith (Format.asprintf "c_of_ocaml: no static data for %a" Var.print x)

let global_address st x = Lw_data.address (Var.Hashtbl.find st.mc.global_offsets x)

let var st x =
  match location st.c x with
  | Some Local -> [ Local_get (local st x) ]
  | Some (Global _) -> global_address st x @ [ Load (I32_load, 0) ]
  | Some (Static _) -> static_code st x
  | Some (Env i) -> field [ Local_get (local st st.c.env_var) ] i
  | Some (Sibling 0) -> [ Local_get (local st st.c.env_var) ]
  | Some (Sibling d) -> [ Local_get (local st st.c.env_var); i32 (4 * d); i32_add ]
  | None -> failwith (Format.asprintf "c_of_ocaml: unbound variable %a" Var.print x)

let set st x e =
  match location st.c x with
  | Some Local -> (
      match Var.Hashtbl.find_opt st.c.slots x with
      | Some i ->
          [ Local_get st.fp ] @ e @ [ Local_tee (local st x); Store (I32_store, 4 * i) ]
      | None -> e @ [ Local_set (local st x) ])
  | Some (Global _) -> global_address st x @ e @ [ Store (I32_store, 0) ]
  | Some (Env _ | Sibling _ | Static _) | None ->
      failwith (Format.asprintf "c_of_ocaml: variable %a is not local" Var.print x)

let reload st l =
  let c = st.c in
  Var.Set.elements
    (List.fold_left l ~init:Var.Set.empty ~f:(fun acc x ->
         if Var.equal x c.env_var then Var.Set.add x acc else use c x acc))
  |> List.concat_map ~f:(fun x ->
      match Var.Hashtbl.find_opt c.slots x with
      | Some i -> [ Local_get st.fp; Load (I32_load, 4 * i); Local_set (local st x) ]
      | None -> [])

let as_repr st r x =
  let e = var st x in
  let own = var_repr st.c x in
  if repr_equal own r
  then e
  else
    match own with
    | Value -> (
        match Typing.var_type st.c.out.types x with
        | Typing.Int _ -> zero_repr r
        | _ -> unbox r e)
    | Double | Unboxed_int64 | Unboxed_int32 | Unboxed_nativeint ->
        failwith (Format.asprintf "c_of_ocaml: %a would need to be boxed" Var.print x)

let as_value st x = as_repr st Value x

let code_constant st c =
  match c with
  | Tuple (tag, [||], _, _) -> atom st.e tag
  | _ -> Lw_data.word_code st.mc.data (Lw_data.constant st.mc.data c)

let constant_repr st c r =
  match r, c with
  | Value, _ -> code_constant st c
  | Double, Float f -> [ F64_const f ]
  | Unboxed_int64, Int64 i -> [ I64_const i ]
  | Unboxed_int32, Int32 i -> [ I32_const i ]
  | Unboxed_nativeint, NativeInt i -> [ I32_const (Int64.to_int32 i) ]
  | _ -> failwith "c_of_ocaml: a constant of the wrong type"

let prim_arg st a =
  match a with
  | Pv x ->
      { Lw_prim.a_typ = Typing.var_type st.c.out.types x
      ; a_const = None
      ; get = (fun r -> as_repr st r x)
      }
  | Pc c ->
      { Lw_prim.a_typ = Typing.constant_type c
      ; a_const = Some c
      ; get = (fun r -> constant_repr st c r)
      }

let define st x r e =
  let own = var_repr st.c x in
  let e =
    if repr_equal own r
    then e
    else
      match r, own with
      | Value, _ -> unbox own e
      | _, Value -> box st.e r e
      | _ -> failwith (Format.asprintf "c_of_ocaml: %a of the wrong type" Var.print x)
  in
  set st x e

let pop_frame st = set_sp st.e [ Local_get st.fp; i32 (4 * st.frame_size); i32_add ]

let return_ st e = if not st.c.framed then e @ [ Return ] else e @ pop_frame st @ [ Return ]

let raise_ st br traps e =
  match traps with
  | [] -> return_ st e
  | { exn_var; id } :: _ -> set st exn_var (extract_exception e) @ br (-2 - id)

let check_exn st br traps =
  is_exception_result [ Local_get st.r ]
  @ [ If (None, raise_ st br traps [ Local_get st.r ], []) ]

let overflow st br traps =
  if List.is_empty traps && not st.c.raises
  then call st.e "camlc_fatal_stack_overflow" [] [] @ [ Unreachable ]
  else raise_ st br traps (call_v st.e "camlc_stack_overflow" 0)

let shadow_alloc st br traps p words =
  get_sp st.e
  @ [ i32 (4 * words); i32_sub; Local_tee p ]
  @ stack_limit st.e
  @ [ i32_lt_u; If (None, overflow st br traps, []) ]
  @ set_sp st.e [ Local_get p ]

let shadow_free st p words = set_sp st.e [ Local_get p; i32 (4 * words); i32_add ]

let branch_to st br (pc, args) =
  let params = (Addr.Map.find pc st.c.blocks).params in
  let moves =
    List.filter_map (List.combine params args) ~f:(fun (p, a) ->
        if Var.equal p a then None else Some (p, a))
  in
  let push =
    match st.c.framed_blocks with
    | Some s when (not st.c.framed) && Addr.Set.mem pc s -> st.push
    | Some _ | None -> []
  in
  let moves =
    match moves with
    | [] -> []
    | [ (p, a) ] -> set st p (as_repr st (var_repr st.c p) a)
    | _ ->
        let temps =
          List.map moves ~f:(fun (p, a) ->
              let r = var_repr st.c p in
              let t = fresh st.e (wasm_type r) in
              t, as_repr st r a @ [ Local_set t ])
        in
        List.concat_map temps ~f:snd
        @ List.concat
            (List.map2 moves temps ~f:(fun (p, _) (t, _) -> set st p [ Local_get t ]))
  in
  push @ moves @ br pc

let alloc_block st ~reload ~tag ~prefix fields =
  let wosize = List.length prefix + List.length fields in
  let k = List.length prefix in
  let store i e = [ Local_get st.b ] @ e @ [ Store (I32_store, 4 * i) ] in
  if wosize <= 256
  then
    alloc_small st.e ~wosize ~tag
    @ [ Local_set st.b ]
    @ reload
    @ List.concat (List.mapi prefix ~f:store)
    @ List.concat (List.mapi fields ~f:(fun i e -> store (i + k) e))
  else
    [ i32 wosize; i32 tag ]
    @ call st.e "caml_alloc_shr" [ I32; I32 ] [ I32 ]
    @ [ Local_set st.b ]
    @ reload
    @ List.concat (List.mapi prefix ~f:store)
    @ List.concat
        (List.mapi fields ~f:(fun i e ->
             [ Local_get st.b; i32 (4 * (i + k)); i32_add ]
             @ e
             @ call st.e "caml_initialize" [ I32; I32 ] []))

let closure_words mc functions ~fun_word =
  let startenv, positions = closure_layout functions in
  List.concat
    (List.map2 functions positions ~f:(fun (g, arity) pos ->
         let code =
           [ fun_word (fun_name mc g)
           ; `Int (make_closinfo ~arity ~delta:(startenv - pos))
           ]
         in
         let code =
           if List.length functions > 1 && arity >= 2
           then code @ [ `Int (Int32.of_int 1) ]
           else code
         in
         if pos = 0
         then code
         else `Int (header ~wosize:pos ~tag:Obj.infix_tag ~color:0) :: code))

let static_closure mc functions =
  let words =
    List.map
      (closure_words mc functions ~fun_word:(fun n -> `Fun n))
      ~f:(fun w ->
        match w with
        | `Int n -> Lw_data.W_int n
        | `Fun n -> Lw_data.W_fun n)
  in
  let off = Lw_data.block mc.data ~tag:Obj.closure_tag words in
  let _, positions = closure_layout functions in
  List.map2 functions positions ~f:(fun (g, _) pos ->
      g, S_word (Lw_data.W_addr (off + (4 * (pos + 1)))))

let translate_closure st f =
  let info = Var.Map.find f st.c.closures in
  match info.functions with
  | (f0, _) :: _ when not (Var.equal f f0) -> []
  | functions ->
      if List.is_empty info.free_variables
      then List.concat_map functions ~f:(fun (g, _) -> set st g (static_code st g))
      else
        let _, positions = closure_layout functions in
        let prefix =
          List.map
            (closure_words st.mc functions ~fun_word:(fun n -> `Fun n))
            ~f:(fun w ->
              match w with
              | `Int n -> [ I32_const n ]
              | `Fun n -> fun_ptr st.mc n)
        in
        alloc_block
          st
          ~reload:(reload st info.free_variables)
          ~tag:Obj.closure_tag
          ~prefix
          (List.map info.free_variables ~f:(fun x -> as_value st x))
        @ set st f [ Local_get st.b ]
        @ List.concat
            (List.map2 functions positions ~f:(fun (g, _) pos ->
                 if pos > 0
                 then set st g [ Local_get st.b; i32 (4 * pos); i32_add ]
                 else []))

type target =
  | Direct of string
  | Indirect of int * instr list

let call_target t =
  match t with
  | Direct name -> [ Call name ]
  | Indirect (n, f) -> field f 0 @ [ Call_indirect (value_type (n + 1)) ]

let tail_call_target t =
  match t with
  | Direct name -> [ Return_call name ]
  | Indirect (n, f) -> field f 0 @ [ Return_call_indirect (value_type (n + 1)) ]

let apply st x ~f ~args ~exact =
  let n = List.length args in
  let reprs = callee_reprs st.c x ~f ~args ~exact in
  let boxed = boxed_arguments st.c x ~f ~args ~exact in
  let j = ref 0 in
  let args =
    List.map2 (List.combine args reprs) boxed ~f:(fun (a, r) b ->
        if b
        then (
          let e = [ Local_get st.bx; Load (I32_load, 4 * !j) ] in
          incr j;
          e)
        else as_repr st r a)
  in
  let fe = as_value st f in
  match callee st.c x ~f ~exact with
  | Known g -> Direct (fun_name st.mc g), List.concat args @ fe
  | Known_direct _ -> failwith "c_of_ocaml: CPS calls are not supported"
  | Unknown ->
      if exact
      then Indirect (n, fe), List.concat args @ fe
      else (
        apply_arity st.c.out n;
        Direct (Printf.sprintf "camlc_apply%d" n), fe @ List.concat args)

let boxing_prelude st br traps x ~f ~args ~exact =
  let boxed =
    List.filter_map
      (List.combine args (boxed_arguments st.c x ~f ~args ~exact))
      ~f:(fun (a, b) -> if b then Some a else None)
  in
  let k = List.length boxed in
  if k = 0
  then 0, []
  else
    ( k
    , shadow_alloc st br traps st.bx k
      @ List.concat
          (List.init ~len:k ~f:(fun i ->
               [ Local_get st.bx; val_unit; Store (I32_store, 4 * i) ]))
      @ List.concat
          (List.mapi boxed ~f:(fun i a ->
               [ Local_get st.bx ]
               @ box st.e (var_repr st.c a) (var st a)
               @ [ Store (I32_store, 4 * i) ]))
      @ reload st (f :: args) )

let translate_tail_call st br x ~f ~args ~exact =
  let k, prelude = boxing_prelude st br [] x ~f ~args ~exact in
  let kind = callee st.c x ~f ~exact in
  let target, args = apply st x ~f ~args ~exact in
  let ret =
    match kind with
    | Known g -> Var.Hashtbl.find st.c.out.fun_returns g
    | Known_direct _ | Unknown -> Value
  in
  if (not (repr_equal ret st.c.ret)) && repr_equal st.c.ret Value
  then failwith "c_of_ocaml: an unboxed result would need to be boxed";
  let pop =
    if not st.c.framed
    then if k > 0 then shadow_free st st.bx k else []
    else pop_frame st
  in
  prelude
  @ args
  @ pop
  @
  if repr_equal ret st.c.ret
  then tail_call_target target
  else call_target target @ unbox st.c.ret [] @ [ Return ]

let poll st ~on_exn vars =
  let n = List.length vars in
  let pp = fresh st.e I32 in
  poll_needed st.e
  @ [ If
        ( None
        , (if n = 0
           then []
           else
             get_sp st.e
             @ [ i32 (4 * n); i32_sub; Local_tee pp ]
             @ thread st.e
             @ [ Local_get pp; Store (I32_store, sp_offset) ]
             @ List.concat
                 (List.mapi vars ~f:(fun i l ->
                      [ Local_get pp; Local_get l; Store (I32_store, 4 * i) ])))
          @ call_v st.e "camlc_poll" 0
          @ [ Local_set st.r ]
          @ (if n = 0
             then []
             else
               List.concat
                 (List.mapi vars ~f:(fun i l ->
                      [ Local_get pp; Load (I32_load, 4 * i); Local_set l ]))
               @ shadow_free st pp n)
          @ is_exception_result [ Local_get st.r ]
          @ [ If (None, on_exn, []) ]
        , [] )
    ]

let translate_instr st br traps (i : Code.instr) =
  match i with
  | Let (x, e) -> (
      match e with
      | Apply { f; args; exact } ->
          let k, prelude = boxing_prelude st br traps x ~f ~args ~exact in
          let raises, ret =
            match callee st.c x ~f ~exact with
            | Known g ->
                Var.Set.mem g st.c.out.raising, Var.Hashtbl.find st.c.out.fun_returns g
            | Known_direct _ | Unknown -> true, Value
          in
          if (not (repr_equal ret Value)) && repr_equal (var_repr st.c x) Value
          then failwith "c_of_ocaml: an unboxed result would need to be boxed";
          let target, args = apply st x ~f ~args ~exact in
          let free = if k = 0 then [] else shadow_free st st.bx k in
          if not raises
          then prelude @ define st x ret (args @ call_target target @ free)
          else
            prelude
            @ args
            @ call_target target
            @ [ Local_set st.r ]
            @ free
            @ check_exn st br traps
            @ define st x Value [ Local_get st.r ]
      | Block (tag, a, _, _, _) ->
          if Array.length a = 0
          then set st x (atom st.e tag)
          else if tag = Obj.double_array_tag
          then
            let wosize = Array.length a * 2 in
            (if wosize <= 256
             then alloc_small st.e ~wosize ~tag
             else [ i32 wosize; i32 tag ] @ call st.e "caml_alloc_shr" [ I32; I32 ] [ I32 ])
            @ [ Local_set st.b ]
            @ reload st (Array.to_list a)
            @ List.concat
                (List.mapi (Array.to_list a) ~f:(fun i y ->
                     [ Local_get st.b ] @ as_repr st Double y @ [ Store (F64_store, 8 * i) ]))
            @ set st x [ Local_get st.b ]
          else
            alloc_block
              st
              ~reload:(reload st (Array.to_list a))
              ~tag
              ~prefix:[]
              (List.map (Array.to_list a) ~f:(fun y -> as_value st y))
            @ set st x [ Local_get st.b ]
      | Field (y, i, (Non_float | Immediate)) -> define st x Value (field (as_value st y) i)
      | Field (y, i, Float) ->
          define st x Double (as_value st y @ [ Load (F64_load, 8 * i) ])
      | Closure _ -> translate_closure st x
      | Constant c -> set st x (constant_repr st c (var_repr st.c x))
      | Special (Alias_prim name) ->
          failwith (Printf.sprintf "c_of_ocaml: unsupported alias primitive %s" name)
      | Prim (Extern (name, _), args) -> (
          let args = List.map args ~f:(fun a -> prim_arg st a) in
          let n = List.length args in
          match Lw_prim.primitive st.e st.mc.data st.c.out name args with
          | Plain (r, e) -> define st x r e
          | Ccallv ->
              let argv = fresh st.e I32 in
              shadow_alloc st br traps argv n
              @ List.concat
                  (List.mapi args ~f:(fun i a ->
                       [ Local_get argv ] @ a.Lw_prim.get Value @ [ Store (I32_store, 4 * i) ]))
              @ [ Global_get (got_func st.e.m name); Local_get argv; i32 n ]
              @ call_v st.e "camlc_ccallv" 3
              @ [ Local_set st.r ]
              @ shadow_free st argv n
              @ check_exn st br traps
              @ define st x Value [ Local_get st.r ]
          | Checked e ->
              e @ [ Local_set st.r ] @ check_exn st br traps @ define st x Value [ Local_get st.r ]
          | Guarded (check, r, e) ->
              check @ [ Local_set st.r ] @ check_exn st br traps @ define st x r e)
      | Prim (p, args) -> (
          let args = List.map args ~f:(fun a -> (prim_arg st a).get Value) in
          let plain e = define st x Value e in
          match p, args with
          | Vectlength Value, [ a ] -> plain (val_long (wosize a))
          | Vectlength Float, [ a ] -> plain (val_long (wosize a @ [ i32 1; i32_shr_u ]))
          | Vectlength Generic, [ a ] ->
              let t = fresh st.e I32 in
              plain
                (val_long
                   (a
                   @ [ Local_set t ]
                   @ wosize [ Local_get t ]
                   @ wosize [ Local_get t ]
                   @ [ i32 1; i32_shr_u ]
                   @ tag_val [ Local_get t ]
                   @ [ i32 Obj.double_array_tag; i32_ne; Select ]))
          | Array_get (Non_float | Immediate | Float), [ a; i ] ->
              plain (field_addr a i @ [ Load (I32_load, 0) ])
          | Not, [ a ] -> plain (val_bool (a @ [ val_false; i32_eq ]))
          | IsInt _, [ a ] -> plain (val_bool (is_long a))
          | Eq _, [ a; b ] -> plain (val_bool (a @ b @ [ i32_eq ]))
          | Neq _, [ a; b ] -> plain (val_bool (a @ b @ [ i32_ne ]))
          | Lt, [ a; b ] -> plain (val_bool (a @ b @ [ i32_lt_s ]))
          | Le, [ a; b ] -> plain (val_bool (a @ b @ [ i32_le_s ]))
          | Ult, [ a; b ] -> plain (val_bool (a @ b @ [ i32_lt_u ]))
          | (Vectlength _ | Array_get _ | Not | IsInt _ | Eq _ | Neq _ | Lt | Le | Ult), _
            -> assert false
          | Extern _, _ -> assert false))
  | Assign (x, y) -> set st x (as_repr st (var_repr st.c x) y)
  | Set_field (x, i, (Non_float | Immediate), y) ->
      modify st.e (as_value st x @ [ i32 (4 * i); i32_add ]) (as_value st y)
  | Set_field (x, i, Float, y) ->
      as_value st x @ as_repr st Double y @ [ Store (F64_store, 8 * i) ]
  | Offset_ref (x, n) ->
      let x = as_value st x in
      x @ x @ [ Load (I32_load, 0); i32 (2 * n); i32_add; Store (I32_store, 0) ]
  | Array_set (x, i, y) ->
      modify st.e (field_addr (as_value st x) (as_value st i)) (as_value st y)
  | Event _ -> []

let translate_last st br traps (last : Code.last) =
  match last with
  | Return x ->
      let own = var_repr st.c x in
      let e =
        if repr_equal st.c.ret Value && not (repr_equal own Value)
        then box st.e own (var st x)
        else as_repr st st.c.ret x
      in
      return_ st e
  | Raise (x, _) -> (
      match traps with
      | [] -> return_ st (make_exception_result (as_value st x))
      | { exn_var; id } :: _ -> set st exn_var (as_value st x) @ br (-2 - id))
  | Stop -> return_ st [ val_unit ]
  | Branch cont | Pushtrap (cont, _, _) | Poptrap cont -> branch_to st br cont
  | Cond (x, c1, c2) ->
      as_value st x
      @ [ val_false; i32_ne; If (None, branch_to st br c1, branch_to st br c2) ]
  | Switch (x, conts) ->
      let n = Array.length conts in
      let labels = Array.init n ~f:(fun _ -> fresh_label ()) in
      let rec nest k =
        if k < 0
        then
          long_val (as_value st x)
          @ [ Br_table (Array.to_list (Array.sub labels ~pos:0 ~len:(n - 1)), labels.(n - 1))
            ]
        else [ Block (labels.(k), None, nest (k - 1)) ] @ branch_to st br conts.(k)
      in
      nest (n - 1)

let entry_node = -1

let translate_function
    mc
    facts
    global_flow_info
    blocks
    closures
    ~fn
    ~name
    ~params
    ~param_reprs
    ~env
    ~static_env
    ~source_name
    ~raises
    (pc, args) =
  let a =
    analyze
      mc.out
      facts
      global_flow_info
      blocks
      closures
      ~fn
      ~params
      ~param_reprs
      ~env
      ~static_env
      ~source_name
      ~raises
      (pc, args)
  in
  let ctx = a.ctx in
  let nparams = List.length params + if List.is_empty env then 0 else 1 in
  let e = { m = mc.m; locals = { next = nparams; types = [] } } in
  let vars = Var.Hashtbl.create 64 in
  List.iteri params ~f:(fun i x -> Var.Hashtbl.replace vars x i);
  if not (List.is_empty env) then Var.Hashtbl.replace vars ctx.env_var (nparams - 1);
  List.iter a.locals ~f:(fun x ->
      if not (Var.Hashtbl.mem vars x)
      then Var.Hashtbl.replace vars x (fresh e (wasm_type (var_repr ctx x))));
  let st =
    { mc
    ; c = ctx
    ; e
    ; vars
    ; fp = fresh e I32
    ; bx = fresh e I32
    ; r = fresh e I32
    ; b = fresh e I32
    ; frame_size = a.frame_size
    ; push = []
    }
  in
  let overflow_return =
    if raises
    then call_v e "camlc_stack_overflow" 0 @ [ Return ]
    else call e "camlc_fatal_stack_overflow" [] [] @ [ Unreachable ]
  in
  let segment_code () =
    match fn with
    | Some f ->
        let reprs = Var.Hashtbl.find mc.out.fun_reprs f in
        let args =
          List.mapi params ~f:(fun i x -> List.nth reprs i, Local_get (local st x))
          @ if List.is_empty env then [] else [ Value, Local_get (nparams - 1) ]
        in
        let thunk = segment_thunk mc ctx.ret (List.map args ~f:fst) in
        List.concat
          (List.mapi args ~f:(fun i (r, x) ->
               thread e @ [ x; Store (store_of r, seg_offset (i + 1)) ]))
        @ thread e
        @ fun_ptr mc (fun_name mc f)
        @ [ Store (I32_store, seg_fn_offset) ]
        @ fun_ptr mc thunk
        @ [ i32 a.frame_size ]
        @ call e "camlc_segment" [ I32; I32 ] []
        @ thread e
        @ [ Load (load_of ctx.ret, seg_offset 0); Return ]
    | None -> overflow_return
  in
  let below l = [ Local_get st.fp ] @ l @ [ i32_lt_u ] in
  let frame_check ~restartable =
    if restartable && Option.is_some fn && a.recursive_calls > 0
    then
      below (segment_limit e)
      @ [ If
            ( None
            , below (stack_limit e) @ [ If (None, overflow_return, []) ] @ segment_code ()
            , [] )
        ]
    else below (stack_limit e) @ [ If (None, overflow_return, []) ]
  in
  let alloc_frame ~restartable ~from =
    get_sp e
    @ [ i32 (4 * a.frame_size); i32_sub; Local_set st.fp ]
    @ frame_check ~restartable
    @ set_sp e [ Local_get st.fp ]
    @ List.concat
        (List.init ~len:(a.frame_size - from) ~f:(fun i ->
             [ Local_get st.fp; val_unit; Store (I32_store, 4 * (i + from)) ]))
  in
  Option.iter a.restartable ~f:(fun restartable ->
      st.push <- alloc_frame ~restartable ~from:0);
  let clear_slots d =
    List.concat_map (IntSet.elements d) ~f:(fun i ->
        [ Local_get st.fp; val_unit; Store (I32_store, 4 * i) ])
  in
  let handlers = Int.Hashtbl.create 16 in
  List.iter a.pcs ~f:(fun pc ->
      match (Addr.Map.find pc blocks).branch with
      | Pushtrap (_, _, handler) ->
          Int.Hashtbl.replace handlers (-2 - Addr.Hashtbl.find ctx.handler_ids pc) handler
      | _ -> ());
  let prologue () =
    (if a.entry_poll
     then
       poll
         st
         ~on_exn:[ Local_get st.r; Return ]
         (List.concat
            (List.map params ~f:(fun x -> if gc_value ctx x then [ local st x ] else []))
         @ if List.is_empty env || static_env then [] else [ nparams - 1 ])
     else [])
    @ (if a.frame_size > 0 && Option.is_none ctx.framed_blocks
       then alloc_frame ~restartable:true ~from:a.initialized
       else [])
    @ List.concat_map params ~f:(fun x ->
        match Var.Hashtbl.find_opt ctx.slots x with
        | Some i -> [ Local_get st.fp; Local_get (local st x); Store (I32_store, 4 * i) ]
        | None -> [])
    @
    match Var.Hashtbl.find_opt ctx.slots ctx.env_var with
    | Some i -> [ Local_get st.fp; Local_get (nparams - 1); Store (I32_store, 4 * i) ]
    | None -> []
  in
  let emit_block pc br =
    let block = Addr.Map.find pc blocks in
    let traps = Addr.Hashtbl.find ctx.traps pc in
    (match ctx.framed_blocks with
    | Some s -> ctx.framed <- Addr.Set.mem pc s
    | None -> ());
    let code = ref [] in
    let emit l = code := l :: !code in
    let dirty = ref (a.block_dirty_in pc) in
    if Addr.Set.mem pc a.loop_polls
    then (
      if ctx.framed
      then (
        let clear, d = a.through_gc_point !dirty (Addr.Hashtbl.find a.live_in pc) in
        emit (clear_slots clear);
        dirty := d);
      emit
        (poll
           st
           ~on_exn:(raise_ st br traps [ Local_get st.r ])
           (Addr.Hashtbl.find a.live_in pc
           |> Var.Set.elements
           |> List.filter ~f:(fun x -> gc_value ctx x)
           |> List.map ~f:(fun x -> local st x))));
    let translate_body ?(live_end = live_out ctx a.live_in pc) body =
      let body = Array.of_list body in
      let live_after = a.live_after_body ~live_end body in
      Array.iteri body ~f:(fun k i ->
          (match gc_point ctx i with
          | (`Call | `Alloc) as g when ctx.framed ->
              let clear, d = a.through_gc_point !dirty (a.gc_live_at live_after g k i) in
              emit (clear_slots clear);
              dirty := d
          | `Call | `Alloc | `No | `Raise -> ());
          (match instr_defs i with
          | Some x -> dirty := a.add_slot x !dirty
          | None -> ());
          emit (translate_instr st br traps i);
          match gc_point ctx i with
          | `Call | `Alloc ->
              let live =
                match instr_defs i with
                | Some x -> Var.Set.remove x live_after.(k)
                | None -> live_after.(k)
              in
              emit (reload st (Var.Set.elements live))
          | `No | `Raise -> ())
    in
    let tail_call =
      let rec strip_events l =
        match l with
        | Event _ :: r -> strip_events r
        | _ -> l
      in
      match strip_events (List.rev block.body), block.branch, traps with
      | Let (x, Apply { f; args; exact }) :: rem, Return y, [] when Var.equal x y ->
          Some (List.rev rem, x, f, args, exact)
      | _ -> None
    in
    (match tail_call with
    | Some (body, x, f, args, exact) ->
        translate_body
          ~live_end:(instr_uses ctx (Let (x, Apply { f; args; exact })) Var.Set.empty)
          body;
        emit (translate_tail_call st br x ~f ~args ~exact)
    | None ->
        translate_body block.body;
        if ctx.framed && Addr.Set.mem pc a.loop_entries
        then (
          let clear, d = a.through_gc_point !dirty (live_out ctx a.live_in pc) in
          emit (clear_slots clear);
          dirty := d);
        emit (translate_last st br traps block.branch));
    List.concat (List.rev !code)
  in
  let emit_handler n br =
    let handler = Int.Hashtbl.find handlers n in
    reload
      st
      (Var.Set.elements
         (Var.Set.union
            (Addr.Hashtbl.find_opt a.live_in (fst handler)
            |> Option.value ~default:Var.Set.empty)
            (use_list ctx (snd handler) Var.Set.empty)))
    @ branch_to st br handler
  in
  let succs n =
    if n = entry_node
    then [ pc ]
    else if n < entry_node
    then [ fst (Int.Hashtbl.find handlers n) ]
    else
      let block = Addr.Map.find n blocks in
      let s =
        match block.branch with
        | Return _ | Raise _ | Stop -> []
        | Branch (p, _) | Poptrap (p, _) | Pushtrap ((p, _), _, _) -> [ p ]
        | Cond (_, (p1, _), (p2, _)) -> [ p1; p2 ]
        | Switch (_, conts) -> Array.to_list (Array.map conts ~f:fst)
      in
      match Addr.Hashtbl.find ctx.traps n with
      | { id; _ } :: _ -> s @ [ -2 - id ]
      | [] -> s
  in
  let body =
    Lw_struct.f
      ~entry:entry_node
      ~succs
      ~merge:(fun n -> n < entry_node)
      ~emit:(fun n branch ->
        let br m =
          let framed = ctx.framed in
          let code = branch m in
          ctx.framed <- framed;
          code
        in
        if n = entry_node
        then prologue () @ branch_to st br (pc, args)
        else if n < entry_node
        then emit_handler n br
        else emit_block n br)
  in
  add_func
    mc.m
    { f_name = name
    ; f_type =
        { params =
            List.map params ~f:(fun x -> wasm_type (var_repr ctx x))
            @ if List.is_empty env then [] else [ I32 ]
        ; results = [ wasm_type ctx.ret ]
        }
    ; f_locals = List.rev e.locals.types
    ; f_body = body @ [ Unreachable ]
    }
