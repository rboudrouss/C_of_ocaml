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
  { params = List.map (Var.Hashtbl.find mc.out.fun_reprs f) ~f:wasm_type @ [ I32 ]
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
  (if not (has_func mc.m name)
   then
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

let cps_stack_helper mc n =
  let name = Printf.sprintf "camlc_c_%d" n in
  (if not (has_func mc.m name)
   then
     let env = { m = mc.m; locals = { next = n + 1; types = [] } } in
     let args = fresh env I32 in
     let r = fresh env I32 in
     let body =
       get_sp env
       @ [ i32 (4 * n); i32_sub; Local_tee args ]
       @ stack_limit env
       @ [ i32_lt_u; If (None, call_v env "camlc_stack_overflow" 0 @ [ Return ], []) ]
       @ set_sp env [ Local_get args ]
       @ List.concat
           (List.init ~len:n ~f:(fun i ->
                [ Local_get args; Local_get (i + 1); Store (I32_store, 4 * i) ]))
       @ [ Local_get 0; i32 n; Local_get args ]
       @ call_v env "camlc_cps_stack" 3
       @ [ Local_set r ]
       @ set_sp env [ Local_get args; i32 (4 * n); i32_add ]
       @ [ Local_get r ]
     in
     add_func
       mc.m
       { f_name = name
       ; f_type = value_type (n + 1)
       ; f_locals = List.rev env.locals.types
       ; f_body = body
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
  ; mutable cold : ((instr list * bool) * (label * instr list)) list
  ; lengths : int Var.Hashtbl.t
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

let set_length st x =
  match Var.Hashtbl.find_opt st.lengths x with
  | Some l -> wosize (var st x) @ [ Local_set l ]
  | None -> []

let set st x e =
  (match location st.c x with
    | Some Local -> (
        match Var.Hashtbl.find_opt st.c.slots x with
        | Some i ->
            [ Local_get st.fp ] @ e @ [ Local_tee (local st x); Store (I32_store, 4 * i) ]
        | None -> e @ [ Local_set (local st x) ])
    | Some (Global _) -> global_address st x @ e @ [ Store (I32_store, 0) ]
    | Some (Env _ | Sibling _ | Static _) | None ->
        failwith (Format.asprintf "c_of_ocaml: variable %a is not local" Var.print x))
  @ set_length st x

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
      ; length =
          Option.map (Var.Hashtbl.find_opt st.lengths x) ~f:(fun l -> [ Local_get l ])
      }
  | Pc c ->
      { Lw_prim.a_typ = Typing.constant_type c
      ; a_const = Some c
      ; get = (fun r -> constant_repr st c r)
      ; length = None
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

let return_ st e =
  if not st.c.framed then e @ [ Return ] else e @ pop_frame st @ [ Return ]

let raise_ st br traps e =
  match traps with
  | [] -> return_ st e
  | { exn_var; id } :: _ -> set st exn_var (extract_exception e) @ br (-2 - id)

let cold_exit st raise =
  let key = raise, st.c.framed in
  match List.find_opt st.cold ~f:(fun (k, _) -> Poly.equal k key) with
  | Some (_, (l, _)) -> l
  | None ->
      let l = fresh_label () in
      st.cold <- (key, (l, return_ st raise)) :: st.cold;
      l

let with_cold_exits st body =
  List.fold_left (List.rev st.cold) ~init:body ~f:(fun body (_, (l, code)) ->
      Block (l, None, body) :: code)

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
           if double_translation ()
           then
             code
             @ [ (match Var.Map.find_opt g mc.out.cps_pairs with
                 | Some c -> fun_word (fun_name mc c)
                 | None -> `Host_fun "camlc_no_cps")
               ]
           else if List.length functions > 1 && arity >= 2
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
        | `Fun n -> Lw_data.W_fun n
        | `Host_fun n -> Lw_data.W_host_fun n)
  in
  let off = Lw_data.block mc.data ~tag:Obj.closure_tag words in
  let _, positions = closure_layout functions in
  List.map2 functions positions ~f:(fun (g, _) pos ->
      g, S_word (Lw_data.W_addr (off + (4 * (pos + 1)))))

let translate_closure st f =
  let info = Var.Map.find f st.c.closures in
  match info.functions with
  | _ when Var.Set.mem f st.c.out.cps_sides -> []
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
              | `Fun n -> fun_ptr st.mc n
              | `Host_fun n -> [ Global_get (got_func st.mc.m n) ])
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
  | Apply of int * int * int list

let apply_target ~tail n f args =
  let f = [ Local_get f ] in
  let args = List.map args ~f:(fun a -> Local_get a) in
  let exact = args @ f @ field f 0 in
  let slow = f @ args in
  let slow_name = Printf.sprintf "camlc_apply%d_slow" n in
  arity_closinfo f
  @ [ i32 n; i32_eq ]
  @
  if tail
  then
    If (None, (Hint true :: exact) @ [ Return_call_indirect (value_type (n + 1)) ], [])
    :: (slow @ [ Return_call slow_name ])
  else
    [ If
        ( Some I32
        , (Hint true :: exact) @ [ Call_indirect (value_type (n + 1)) ]
        , slow @ [ Call slow_name ] )
    ]

let call_target t =
  match t with
  | Direct name -> [ Call name ]
  | Indirect (n, f) -> field f 0 @ [ Call_indirect (value_type (n + 1)) ]
  | Apply (n, f, args) -> apply_target ~tail:false n f args

let tail_call_target t =
  match t with
  | Direct name -> [ Return_call name ]
  | Indirect (n, f) -> field f 0 @ [ Return_call_indirect (value_type (n + 1)) ]
  | Apply (n, f, args) -> apply_target ~tail:true n f args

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
  | Unknown when is_cps_call st.c x ->
      out_cps_apply_arity st.c.out n;
      ( Direct
          (Printf.sprintf (if exact then "camlc_call_cps%d" else "camlc_apply_cps%d") n)
      , fe @ List.concat args )
  | Unknown ->
      if exact
      then Indirect (n, fe), List.concat args @ fe
      else (
        apply_arity st.c.out n;
        let t = fresh st.e I32 in
        let ts = List.map args ~f:(fun _ -> fresh st.e I32) in
        ( Apply (n, t, ts)
        , fe
          @ [ Local_set t ]
          @ List.concat (List.map2 args ts ~f:(fun a x -> a @ [ Local_set x ])) ))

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

let translate_direct_cps_call st br x g ~f ~args ~exact =
  let k, prelude = boxing_prelude st br [] x ~f ~args ~exact in
  let reprs = callee_reprs st.c x ~f ~args ~exact in
  let boxed = boxed_arguments st.c x ~f ~args ~exact in
  if not (repr_equal (Var.Hashtbl.find st.c.out.fun_returns g) Value)
  then failwith "c_of_ocaml: an unboxed result would need to be boxed";
  let j = ref 0 in
  let temps =
    List.map2 (List.combine args reprs) boxed ~f:(fun (a, r) b ->
        let e =
          if b
          then (
            let e = [ Local_get st.bx; Load (I32_load, 4 * !j) ] in
            incr j;
            e)
          else as_repr st r a
        in
        let t = fresh st.e (wasm_type r) in
        t, e @ [ Local_set t ])
  in
  let direct, cont = List.take (List.length args - 1) temps in
  let kt = fst (List.hd cont) in
  let fe = fresh st.e I32 in
  let ks = fresh st.e I32 in
  let kk = fresh st.e I32 in
  let pop =
    if not st.c.framed then if k > 0 then shadow_free st st.bx k else [] else pop_frame st
  in
  prelude
  @ List.concat_map temps ~f:snd
  @ as_value st f
  @ [ Local_set fe ]
  @ pop
  @ get_sp st.e
  @ [ i32 4; i32_sub; Local_tee ks ]
  @ stack_limit st.e
  @ [ i32_lt_u; If (None, call_v st.e "camlc_stack_overflow" 0 @ [ Return ], []) ]
  @ [ Local_get ks; Local_get kt; Store (I32_store, 0) ]
  @ set_sp st.e [ Local_get ks ]
  @ List.map direct ~f:(fun (t, _) -> Local_get t)
  @ [ Local_get fe; Call (fun_name st.mc g); Local_set st.r ]
  @ set_sp st.e [ Local_get ks; i32 4; i32_add ]
  @ is_exception_result [ Local_get st.r ]
  @ [ If (None, [ Local_get st.r; Return ], []) ]
  @ [ Local_get st.r; Local_get ks; Load (I32_load, 0); Local_tee kk ]
  @ field [ Local_get kk ] 0
  @ [ Return_call_indirect (value_type 2) ]

let translate_tail_call st br x ~f ~args ~exact =
  match callee st.c x ~f ~exact with
  | Known_direct g -> translate_direct_cps_call st br x g ~f ~args ~exact
  | Known _ | Unknown ->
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
        , Hint false
          ::
          (if n = 0
           then []
           else
             get_sp st.e
             @ [ i32 (4 * n); i32_sub; Local_set pp ]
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
             else
               [ i32 wosize; i32 tag ] @ call st.e "caml_alloc_shr" [ I32; I32 ] [ I32 ])
            @ [ Local_set st.b ]
            @ reload st (Array.to_list a)
            @ List.concat
                (List.mapi (Array.to_list a) ~f:(fun i y ->
                     [ Local_get st.b ]
                     @ as_repr st Double y
                     @ [ Store (F64_store, 8 * i) ]))
            @ set st x [ Local_get st.b ]
          else
            alloc_block
              st
              ~reload:(reload st (Array.to_list a))
              ~tag
              ~prefix:[]
              (List.map (Array.to_list a) ~f:(fun y -> as_value st y))
            @ set st x [ Local_get st.b ]
      | Field (y, i, (Non_float | Immediate)) ->
          define st x Value (field (as_value st y) i)
      | Field (y, i, Float) ->
          define st x Double (as_value st y @ [ Load (F64_load, 8 * i) ])
      | Closure _ -> translate_closure st x
      | Constant c -> set st x (constant_repr st c (var_repr st.c x))
      | Special (Alias_prim name) ->
          failwith (Printf.sprintf "c_of_ocaml: unsupported alias primitive %s" name)
      | Prim (Extern ("caml_cps_closure", _), [ Pv d; Pv _ ]) ->
          define st x Value (as_value st d)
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
                       [ Local_get argv ]
                       @ a.Lw_prim.get Value
                       @ [ Store (I32_store, 4 * i) ]))
              @ primitive_address st.e.m name ~arity:n
              @ [ Local_get argv; i32 n ]
              @ call_v st.e "camlc_ccallv" 3
              @ [ Local_set st.r ]
              @ shadow_free st argv n
              @ check_exn st br traps
              @ define st x Value [ Local_get st.r ]
          | Checked e ->
              e
              @ [ Local_set st.r ]
              @ check_exn st br traps
              @ define st x Value [ Local_get st.r ]
          | Guarded (check, r, e) -> (
              match List.rev check with
              | If (Some I32, raise, [ I32_const 1l ]) :: cond when List.is_empty traps ->
                  List.rev cond
                  @ [ If (None, [ Hint false; Br (cold_exit st raise) ], []) ]
                  @ define st x r e
              | If (Some I32, raise, [ I32_const 1l ]) :: cond ->
                  List.rev cond
                  @ [ If (None, raise @ [ Local_set st.r ] @ check_exn st br traps, []) ]
                  @ define st x r e
              | _ -> check @ [ Local_set st.r ] @ check_exn st br traps @ define st x r e)
          )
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
          @ [ Br_table
                (Array.to_list (Array.sub labels ~pos:0 ~len:(n - 1)), labels.(n - 1))
            ]
        else [ Block (labels.(k), None, nest (k - 1)) ] @ branch_to st br conts.(k)
      in
      nest (n - 1)

let entry_node = -1

let osr_period = 10000

let osr_entries ~fn ~name blocks (ctx : fctx) live_in pc =
  let state = Addr.Hashtbl.create 16 in
  let back = ref [] in
  let preds = Addr.Hashtbl.create 16 in
  let rec visit pc =
    Addr.Hashtbl.add state pc true;
    Code.fold_children
      blocks
      pc
      (fun pc' () ->
        Addr.Hashtbl.add preds pc' pc;
        match Addr.Hashtbl.find_opt state pc' with
        | Some true -> back := (pc, pc') :: !back
        | Some false -> ()
        | None -> visit pc')
      ();
    Addr.Hashtbl.replace state pc false
  in
  visit pc;
  let inner = ref Addr.Set.empty in
  let recursive = ref Addr.Set.empty in
  let calls_itself pc =
    match fn with
    | None -> false
    | Some fn ->
        List.exists (Addr.Map.find pc blocks).body ~f:(fun i ->
            match i with
            | Let (_, Apply { f; _ }) -> Var.equal f fn
            | _ -> false)
  in
  List.iter !back ~f:(fun (src, h) ->
      let body = Addr.Hashtbl.create 16 in
      let rec up pc =
        if not (Addr.Hashtbl.mem body pc)
        then (
          Addr.Hashtbl.add body pc ();
          List.iter (Addr.Hashtbl.find_all preds pc) ~f:up)
      in
      Addr.Hashtbl.add body h ();
      up src;
      if Addr.Hashtbl.fold (fun pc () b -> b || calls_itself pc) body false
      then recursive := Addr.Set.add h !recursive;
      List.iter !back ~f:(fun (_, h') ->
          if h' <> h && Addr.Hashtbl.mem body h' then inner := Addr.Set.add h' !inner));
  let headers =
    ref
      (Addr.Set.diff
         (List.fold_left !back ~init:Addr.Set.empty ~f:(fun s (_, h) -> Addr.Set.add h s))
         !inner)
  in
  let size h =
    let seen = Addr.Hashtbl.create 16 in
    let rec visit pc n =
      if Addr.Hashtbl.mem seen pc
      then n
      else (
        Addr.Hashtbl.add seen pc ();
        Code.fold_children
          blocks
          pc
          visit
          (n + 1 + List.length (Addr.Map.find pc blocks).body))
    in
    visit h 0
  in
  let total = size pc in
  let budget = ref (total + 200) in
  Addr.Set.fold
    (fun h acc ->
      let n = size h in
      if
        List.is_empty (Addr.Hashtbl.find ctx.traps h)
        && (not (Addr.Set.mem h !recursive))
        && n <= !budget
      then (
        budget := !budget - n;
        let block = Addr.Map.find h blocks in
        let live =
          Var.Set.elements (Addr.Hashtbl.find live_in h)
          |> List.filter ~f:(fun x ->
              (not (List.mem ~eq:Var.equal x block.params))
              && (not (Var.equal x ctx.env_var))
              &&
              match location ctx x with
              | Some Local -> true
              | _ -> false)
        in
        Addr.Map.add h (Printf.sprintf "%s$osr%d" name h, block.params @ live) acc)
      else acc)
    !headers
    Addr.Map.empty

let rec translate_function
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
    ?ret
    ?osr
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
      ?ret
      (pc, args)
  in
  let ctx = a.ctx in
  let root = Option.is_none osr in
  let osr =
    match osr with
    | Some o -> o
    | None -> osr_entries ~fn ~name blocks ctx a.live_in pc
  in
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
    ; cold = []
    ; lengths = Var.Hashtbl.create 8
    }
  in
  let defined = Var.Hashtbl.create 64 in
  List.iter params ~f:(fun x -> Var.Hashtbl.replace defined x ());
  let each_instr f =
    List.iter a.pcs ~f:(fun pc -> List.iter (Addr.Map.find pc blocks).body ~f)
  in
  List.iter a.pcs ~f:(fun pc ->
      List.iter (Addr.Map.find pc blocks).params ~f:(fun x ->
          Var.Hashtbl.replace defined x ()));
  each_instr (fun i ->
      match i with
      | Let (x, _) | Assign (x, _) -> Var.Hashtbl.replace defined x ()
      | _ -> ());
  each_instr (fun i ->
      match i with
      | Let
          ( _
          , Prim (Extern (("caml_check_bound" | "caml_check_bound_float"), _), Pv x :: _)
          )
        when Var.Hashtbl.mem defined x
             && repr_equal (var_repr ctx x) Value
             && not (Var.Hashtbl.mem st.lengths x) ->
          Var.Hashtbl.replace st.lengths x (fresh e I32)
      | _ -> ());
  let counter = if Addr.Map.is_empty osr then -1 else fresh e I32 in
  let overflow_return =
    if raises
    then call_v e "camlc_stack_overflow" 0 @ [ Return ]
    else call e "camlc_fatal_stack_overflow" [] [] @ [ Unreachable ]
  in
  let segment_code () =
    match fn with
    | Some f
      when Var.Set.mem f mc.out.cps_fallback
           && repr_equal ctx.ret Value
           && List.for_all (Var.Hashtbl.find mc.out.fun_reprs f) ~f:(fun r ->
               repr_equal r Value) ->
        let helper = cps_stack_helper mc (List.length params) in
        as_value st f
        @ List.map params ~f:(fun x -> Local_get (local st x))
        @ [ Call helper ]
        @ (if raises then [] else call_v e "camlc_cps_stack_noexc" 1)
        @ [ Return ]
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
            , (Hint false :: below (stack_limit e))
              @ [ If (None, overflow_return, []) ]
              @ segment_code ()
            , [] )
        ]
    else below (stack_limit e) @ [ If (None, Hint false :: overflow_return, []) ]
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
    @ (match Var.Hashtbl.find_opt ctx.slots ctx.env_var with
      | Some i -> [ Local_get st.fp; Local_get (nparams - 1); Store (I32_store, 4 * i) ]
      | None -> [])
    @ List.concat_map params ~f:(set_length st)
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
    (match Addr.Map.find_opt pc osr with
    | Some (osr_name, osr_params) when List.is_empty traps ->
        emit
          [ Local_get counter
          ; i32 1
          ; i32_sub
          ; Local_tee counter
          ; i32 0
          ; i32_le_s
          ; If
              ( None
              , (Hint false :: List.map osr_params ~f:(fun x -> Local_get (local st x)))
                @ (if List.is_empty env then [] else [ Local_get (nparams - 1) ])
                @ (if ctx.framed then pop_frame st else [])
                @ [ Return_call osr_name ]
              , [] )
          ]
    | Some _ | None -> ());
    let translate_body ?(live_end = live_out ctx a.live_in pc) body =
      let body = Array.of_list body in
      let live_after = a.live_after_body ~live_end body in
      let needed_after = Array.make (Array.length body) live_end in
      let need = ref live_end in
      for k = Array.length body - 1 downto 0 do
        let i = body.(k) in
        needed_after.(k) <- !need;
        let n =
          match instr_defs i with
          | Some x -> Var.Set.remove x !need
          | None -> !need
        in
        need :=
          match gc_point ctx i with
          | `Call | `Alloc -> instr_uses ctx i Var.Set.empty
          | `No | `Raise -> instr_uses ctx i n
      done;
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
              emit (reload st (Var.Set.elements (Var.Set.inter live needed_after.(k))))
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
        then
          prologue ()
          @ (if counter >= 0 then [ i32 osr_period; Local_set counter ] else [])
          @ branch_to st br (pc, args)
        else if n < entry_node
        then emit_handler n br
        else emit_block n br)
  in
  let body =
    Lw_opt.peephole
      (Lw_opt.cache_globals
         ~fresh:(fun () -> fresh e I32)
         (with_cold_exits st (body @ [ Unreachable ]) @ [ Unreachable ]))
  in
  add_func
    mc.m
    { f_name = name
    ; f_type =
        { params =
            (List.map params ~f:(fun x -> wasm_type (var_repr ctx x))
            @ if List.is_empty env then [] else [ I32 ])
        ; results = [ wasm_type ctx.ret ]
        }
    ; f_locals = List.rev e.locals.types
    ; f_body = body
    };
  if root
  then
    Addr.Map.iter
      (fun h (osr_name, osr_params) ->
        translate_function
          mc
          facts
          global_flow_info
          blocks
          closures
          ~fn:None
          ~name:osr_name
          ~params:osr_params
          ~param_reprs:(List.map osr_params ~f:(fun x -> var_repr ctx x))
          ~env
          ~static_env
          ~source_name
          ~raises
          ~ret:ctx.ret
          ~osr
          (h, (Addr.Map.find h blocks).params))
      osr
