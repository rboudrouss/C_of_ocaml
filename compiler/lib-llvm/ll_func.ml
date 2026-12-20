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

(* The translation of the functions: instructions, closures, applications,
   control flow *)

open! Stdlib
open Code
open! Ll_ir
open! Ll_ctx
open! Ll_value
open! Ll_prim

(* Closures *)

(* The start of the environment, and the position of the code pointer of
   each function: its code pointer, its closure info, then, for an arity of
   2 or more, its code pointer again (the layout of native code, which the
   marshaler of the runtime expects) *)
let closure_layout functions =
  let size arity = if arity >= 2 then 3 else 2 in
  let rec layout pos l =
    match l with
    | [] -> assert false
    | [ (_, arity) ] -> pos + size arity, [ pos ]
    | (_, arity) :: r ->
        let startenv, positions = layout (pos + size arity + 1) r in
        startenv, pos :: positions
  in
  layout 0 functions

let closinfo ~arity ~delta =
  Int64.(
    add
      (add
         (shift_left (of_int arity) ((8 * word_size ()) - 8))
         (shift_left (of_int delta) 1))
      1L)

(* The fields of a closure before its environment *)
let closure_prefix p functions =
  let startenv, positions = closure_layout functions in
  List.concat
    (List.map2 functions positions ~f:(fun (g, arity) pos ->
         let fn = Ll_data.Pointer ("@" ^ Var.Hashtbl.find p.fun_names g) in
         let code = [ fn; Ll_data.Word (closinfo ~arity ~delta:(startenv - pos)) ] in
         let code = if arity >= 2 then code @ [ fn ] else code in
         if pos = 0
         then code
         else
           Ll_data.Word Int64.(logor (shift_left (of_int pos) 10) (of_int Obj.infix_tag))
           :: code))

(* A closed closure: static data *)
let static_closure p functions =
  let prefix = closure_prefix p functions in
  let name = Ll_data.static_block p.out ~constant:true ~tag:Obj.closure_tag prefix in
  let _, positions = closure_layout functions in
  List.map2 functions positions ~f:(fun (g, _) pos ->
      ( g
      , Printf.sprintf
          "addrspacecast (ptr getelementptr inbounds (i8, ptr @%s, iW %d) to ptr \
           addrspace(1))"
          name
          (word_size () * (pos + 1)) ))

let translate_closure ctx f =
  let info = Var.Map.find f ctx.p.closures in
  match info.functions with
  | (f0, _) :: _ when not (Var.equal f f0) -> ()
  | functions ->
      if List.is_empty info.free_variables
      then
        List.iter functions ~f:(fun (g, _) ->
            define ctx g Val (Var.Hashtbl.find ctx.p.statics g))
      else
        let startenv, positions = closure_layout functions in
        let prefix = closure_prefix ctx.p functions in
        let fvs = List.map info.free_variables ~f:(fun x -> as_val ctx x) in
        let wosize = startenv + List.length fvs in
        let v = alloc ctx ~wosize ~tag:Obj.closure_tag in
        List.iteri prefix ~f:(fun i fld ->
            match fld with
            | Ll_data.Pointer s ->
                emitf ctx.b "store ptr %s, ptr addrspace(1) %s" s (field_addr ctx.b v i)
            | Word w ->
                emitf
                  ctx.b
                  "store iW %s, ptr addrspace(1) %s"
                  (word_literal w)
                  (field_addr ctx.b v i)
            | Double _ | Int64 _ -> assert false);
        List.iteri fvs ~f:(fun i x -> init_field ctx ~wosize v (startenv + i) x);
        List.iter2 functions positions ~f:(fun (g, _) pos ->
            define ctx g Val (if pos = 0 then v else field_addr ctx.b v pos))

(* Applications *)

type callee =
  | Known of Var.t
  | Unknown

let callee ctx x ~f ~exact =
  if exact
  then
    match Global_flow.get_unique_closure ctx.p.global_flow_info ~call:x f with
    | Some (g, _, false)
      when Var.Map.mem g ctx.p.closures && Var.Hashtbl.mem ctx.p.fun_names g -> Known g
    | _ -> Unknown
  else Unknown

(* The call of an application: the result representation, whether it may
   raise, and the call text (after [call]) *)
let apply ctx x ~f ~args ~exact =
  let n = List.length args in
  match callee ctx x ~f ~exact with
  | Known g ->
      let params = Var.Hashtbl.find ctx.p.fun_params g in
      let ret = Var.Hashtbl.find ctx.p.fun_ret g in
      let args = List.map2 args params ~f:(fun a r -> lltype r, as_repr ctx r a) in
      let fv = as_val ctx f in
      ( ret
      , Var.Set.mem g ctx.p.raising
      , Printf.sprintf
          "tailcc %s @%s(%s)"
          (lltype ret)
          (Var.Hashtbl.find ctx.p.fun_names g)
          (pass_args ctx.b args (vt, fv)) )
  | Unknown ->
      let args = List.map args ~f:(fun a -> vt, as_val ctx a) in
      let fv = as_val ctx f in
      if exact
      then
        let code = ins ctx.b "load ptr, ptr addrspace(1) %s" fv in
        ( Val
        , true
        , Printf.sprintf "tailcc %s %s(%s)" vt code (pass_args ctx.b args (vt, fv)) )
      else (
        ctx.p.apply_arities <- IntSet.add n ctx.p.apply_arities;
        ( Val
        , true
        , Printf.sprintf
            "tailcc %s @camll_apply%d(%s)"
            vt
            n
            (pass_args ctx.b args (vt, fv)) ))

(* Effect handlers: the runtime switches fibers, and jumps to the closure
   to call on the fiber resumed. The result of [%perform] is the value the
   fiber is resumed with, that of [%resume] the value of the handler which
   returns. *)
let is_effect_primitive name =
  match name with
  | "%resume" | "%perform" | "%reperform" -> true
  | _ -> false

(* The portable runtime switches fibers, then returns the closure to call
   ([camll_msg_n] arguments in [camll_msg]): a handler (with 1 or 3
   arguments) or the function resuming the continuation (1 argument) *)
let returned_closure_call ctx traps name fn args ~tail =
  let b = ctx.b in
  record_sp ctx;
  let h =
    ins
      b
      "call ptr addrspace(1) @%s(%s)%s"
      fn
      (String.concat ~sep:", " (List.map args ~f:(fun a -> vt ^ " " ^ a)))
      (call_site ctx)
  in
  check_exn ctx traps h;
  let msg i =
    ins
      b
      "load ptr addrspace(1), ptr %s"
      (ins
         b
         "getelementptr inbounds [3 x ptr addrspace(1)], ptr %s, iW 0, iW %d"
         (tls b "camll_msg")
         i)
  in
  let call n =
    ctx.p.apply_arities <- IntSet.add n ctx.p.apply_arities;
    let a = List.init ~len:n ~f:msg in
    let text =
      Printf.sprintf
        "tailcc %s @camll_apply%d(%s)"
        vt
        n
        (pass_args b (List.map a ~f:(fun v -> vt, v)) (vt, h))
    in
    if tail
    then (
      let r = ins b "musttail call %s" text in
      emitf b "ret %s %s" vt r;
      None)
    else Some (ins b "call %s" text, current_label b)
  in
  let result =
    if String.equal name "%perform"
    then call 1
    else
      let n = ins b "load i64, ptr %s" (tls b "camll_msg_n") in
      let one = fresh_label b "M" and three = fresh_label b "M" in
      emitf b "br i1 %s, label %%%s, label %%%s" (ins b "icmp eq i64 %s, 1" n) one three;
      switch_to b one;
      let r1 = call 1 in
      switch_to b three;
      let r3 = call 3 in
      match r1, r3 with
      | Some (r1, l1), Some (r3, l3) ->
          let j = fresh_label b "J" in
          switch_to b l1;
          emitf b "br label %%%s" j;
          switch_to b l3;
          emitf b "br label %%%s" j;
          switch_to b j;
          Some (ins b "phi %s [ %s, %%%s ], [ %s, %%%s ]" vt r1 l1 r3 l3, j)
      | _ -> None
  in
  match result with
  | Some (r, _) ->
      check_exn ctx traps r;
      Some r
  | None -> None

let effect_call ctx traps name args ~tail =
  let b = ctx.b in
  let args = List.map args ~f:(fun a -> (prim_arg ctx a).get Val) in
  let fn =
    match name with
    | "%resume" -> "camll_resume"
    | "%perform" -> "camll_perform"
    | _ -> "camll_reperform"
  in
  (* The continuation of [%perform], allocated here, filled by the runtime *)
  let args =
    if String.equal name "%perform"
    then (
      let cont = alloc ctx ~wosize:2 ~tag:Obj.cont_tag in
      store_field b cont 0 val_unit;
      store_field b cont 1 val_unit;
      args @ [ cont ])
    else args
  in
  if !Ll_target.portable
  then returned_closure_call ctx traps name fn args ~tail
  else
    let args = List.map args ~f:(fun a -> vt, a) in
    let last, regs =
      match List.rev args with
      | last :: r -> last, List.rev r
      | [] -> assert false
    in
    let text = Printf.sprintf "tailcc %s @%s(%s)" vt fn (pass_args b regs last) in
    if tail
    then (
      let r = ins b "musttail call %s" text in
      emitf b "ret %s %s" vt r;
      None)
    else
      let r = ins b "call %s%s" text (call_site ctx) in
      check_exn ctx traps r;
      Some r

(* A poll: the asynchronous actions (switches to other threads, signals,
   stop-the-world requests of the other domains...) when requested *)
let poll ctx traps =
  let b = ctx.b in
  let ds = ins b "load ptr, ptr %s" (tls b "caml_state") in
  let lim = ins b "load atomic iW, ptr %s monotonic, align %d" ds (word_size ()) in
  (* The fields of the domain state have 8 bytes *)
  let yp = ins b "load iW, ptr %s" (ins b "getelementptr inbounds i8, ptr %s, iW 8" ds) in
  let p = fresh_label b "P" and n = fresh_label b "N" in
  emitf
    b
    "br i1 %s, label %%%s, label %%%s, %s"
    (ins b "icmp ult iW %s, %s" yp lim)
    p
    n
    unlikely;
  switch_to b p;
  record_sp ctx;
  let r = ins b "call ptr addrspace(1) @camll_poll()" in
  check_exn ctx traps r;
  emitf b "br label %%%s" n;
  switch_to b n

(* The stack check before the calls which may grow the stack: raises
   Stack_overflow when the stack pointer goes below the limit of the
   fiber *)
let check_stack ctx traps =
  let b = ctx.b in
  let sp =
    if !Ll_target.portable
    then ins b "ptrtoint ptr %s to iW" (ins b "call ptr @llvm.stacksave.p0()")
    else ins b "call iW @llvm.read_register.iW(metadata !7)"
  in
  let lim = ins b "load iW, ptr %s" (tls b "camll_stack_limit") in
  let o = fresh_label b "O" and n = fresh_label b "N" in
  emitf
    b
    "br i1 %s, label %%%s, label %%%s, %s"
    (ins b "icmp ult iW %s, %s" sp lim)
    o
    n
    unlikely;
  switch_to b o;
  if repr_equal ctx.ret Val || not (List.is_empty traps)
  then (
    let r = ins b "call ptr addrspace(1) @camll_raise_stack_overflow()" in
    check_exn ctx traps r;
    emit b "unreachable")
  else (
    emit b "call void @camll_fatal_stack_overflow()";
    emit b "unreachable");
  switch_to b n

(* Instructions *)

let translate_instr ctx traps i =
  match i with
  | Let (x, e) -> (
      match e with
      | Apply { f; args; exact } ->
          (match callee ctx x ~f ~exact with
          | Known g when List.is_empty traps -> ctx.callees <- Var.Set.add g ctx.callees
          | Known _ | Unknown -> ());
          let ret, raises, call = apply ctx x ~f ~args ~exact in
          let r = ins ctx.b "call %s%s" call (call_site ctx) in
          if raises && repr_equal ret Val then check_exn ctx traps r;
          define ctx x ret r
      | Block _ when Var.Hashtbl.mem ctx.p.statics x -> ()
      | Block (tag, a, _, _, _) ->
          let n = Array.length a in
          if n = 0
          then
            define
              ctx
              x
              Val
              (ins ctx.b "call ptr addrspace(1) @caml_atom(iW %d) %s" tag leaf)
          else if tag = Obj.double_array_tag
          then (
            let ds = Array.map a ~f:(fun y -> as_repr ctx Dbl y) in
            let v = alloc ctx ~wosize:(n * double_wosize ()) ~tag in
            Array.iteri ds ~f:(fun i d ->
                emitf
                  ctx.b
                  "store double %s, ptr addrspace(1) %s"
                  d
                  (double_field_addr ctx.b v i));
            define ctx x Val v)
          else
            let vs = Array.map a ~f:(fun y -> as_val ctx y) in
            let v = alloc ctx ~wosize:n ~tag in
            Array.iteri vs ~f:(fun i y -> init_field ctx ~wosize:n v i y);
            define ctx x Val v
      | Field (y, i, (Non_float | Immediate)) ->
          define ctx x Val (load_field ctx.b (as_val ctx y) i)
      | Field (y, i, Float) ->
          define
            ctx
            x
            Dbl
            (ins
               ctx.b
               "load double, ptr addrspace(1) %s"
               (double_field_addr ctx.b (as_val ctx y) i))
      | Closure _ -> translate_closure ctx x
      | Constant _
        when Var.Hashtbl.mem ctx.p.statics x && repr_equal (local_repr ctx.p x) Val -> ()
      | Constant c ->
          let r = var_repr ctx x in
          define ctx x r (Ll_data.constant_repr ctx.p.out c r)
      | Special (Alias_prim name) ->
          failwith (Printf.sprintf "llvm_of_ocaml: unsupported alias primitive %s" name)
      | Prim (Extern (name, _), args) when is_effect_primitive name ->
          define ctx x Val (Option.get (effect_call ctx traps name args ~tail:false))
      | Prim (Extern (name, _), args) ->
          let args = List.map args ~f:(fun a -> prim_arg ctx a) in
          let r, v = primitive ctx traps name args in
          define ctx x r v
      | Prim (p, args) ->
          let args = List.map args ~f:(fun a -> prim_arg ctx a) in
          let r, v = simple_prim ctx p args in
          define ctx x r v)
  | Assign (x, y) ->
      let r = var_repr ctx x in
      emitf
        ctx.b
        "store %s %s, ptr %s"
        (lltype r)
        (as_repr ctx r y)
        (Var.Hashtbl.find ctx.assigned x)
  | Set_field (x, i, (Non_float | Immediate), y) ->
      let xv = as_val ctx x in
      let yv = as_val ctx y in
      emitf
        ctx.b
        "call void @camll_modify_field(ptr addrspace(1) %s, ptr addrspace(1) %s) %s"
        (field_addr ctx.b xv i)
        yv
        leaf
  | Set_field (x, i, Float, y) ->
      let xv = as_val ctx x in
      let d = as_repr ctx Dbl y in
      emitf ctx.b "store double %s, ptr addrspace(1) %s" d (double_field_addr ctx.b xv i)
  | Offset_ref (x, n) ->
      let xv = as_val ctx x in
      let old = ins ctx.b "load iW, ptr addrspace(1) %s" xv in
      emitf
        ctx.b
        "store iW %s, ptr addrspace(1) %s"
        (ins ctx.b "add iW %s, %d" old (2 * n))
        xv
  | Array_set (x, i, y) ->
      let xv = as_val ctx x in
      let iv = untag ctx.b (as_int ctx i) in
      let yv = as_val ctx y in
      emitf
        ctx.b
        "call void @camll_modify_field(ptr addrspace(1) %s, ptr addrspace(1) %s) %s"
        (ins ctx.b "getelementptr ptr addrspace(1), ptr addrspace(1) %s, iW %s" xv iv)
        yv
        leaf
  | Event pi -> ctx.position <- Some pi

(* The blocks of the major heap whose fields are computed by the
   instructions before them: allocated before the first of these, and each
   field initialized once computed, so that the fields are not all live
   across the calls computing the next ones (stack maps quadratic in their
   number) *)
let early_blocks ctx l =
  let defined = Var.Hashtbl.create 16 in
  List.iteri l ~f:(fun i instr ->
      match instr with
      | Let (y, _) -> Var.Hashtbl.replace defined y i
      | _ -> ());
  List.filter_map l ~f:(fun instr ->
      match instr with
      | Let (x, Block (tag, a, _, _, _))
        when Array.length a > 256
             && tag <> Obj.double_array_tag
             && not (Var.Hashtbl.mem ctx.p.statics x) ->
          let first =
            Array.fold_left a ~init:max_int ~f:(fun m y ->
                match Var.Hashtbl.find_opt defined y with
                | Some i -> min m i
                | None -> m)
          in
          if first = max_int then None else Some (x, tag, a, first, defined)
      | _ -> None)

let translate_instrs ctx traps l =
  let early = early_blocks ctx l in
  let allocated = Var.Hashtbl.create 4 in
  let init v a ~f =
    Array.iteri a ~f:(fun j y ->
        if f y then init_field ctx ~wosize:(Array.length a) v j (as_val ctx y))
  in
  let rec loop k l =
    match l with
    | [] -> ctx.call_position <- None
    | i :: r ->
        List.iter early ~f:(fun (x, tag, a, first, defined) ->
            if first = k
            then (
              Ll_data.declare
                ctx.p.out
                "caml_alloc"
                "declare ptr addrspace(1) @caml_alloc(iW, i32)";
              record_sp ctx;
              let v =
                ins
                  ctx.b
                  "call ptr addrspace(1) @caml_alloc(iW %d, i32 %d)%s"
                  (Array.length a)
                  tag
                  (call_site ctx)
              in
              init v a ~f:(fun y ->
                  match Var.Hashtbl.find_opt defined y with
                  | Some d -> d < first
                  | None -> true);
              Var.Hashtbl.replace allocated x v));
        ctx.call_position <-
          (match r with
          | Event pi :: _ -> Some pi
          | _ -> None);
        (match i with
        | Let (x, Block _) when Var.Hashtbl.mem allocated x ->
            define ctx x Val (Var.Hashtbl.find allocated x)
        | _ -> translate_instr ctx traps i);
        (match i with
        | Let (y, _) ->
            List.iter early ~f:(fun (x, _, a, _, _) ->
                match Var.Hashtbl.find_opt allocated x with
                | Some v -> init v a ~f:(Var.equal y)
                | None -> ())
        | _ -> ());
        loop (k + 1) r
  in
  loop 0 l

let translate_last ctx pc traps last =
  match last with
  | Return x -> return_value ctx ctx.ret (as_repr ctx ctx.ret x)
  | Raise (x, kind) ->
      let exn = as_val ctx x in
      (match kind with
      | `Normal -> backtrace ctx (`Raise (exn, false))
      | `Reraise -> backtrace ctx (`Raise (exn, true))
      | `Notrace -> ());
      raise_exn ctx traps exn
  | Stop -> return_value ctx Val val_unit
  | Branch cont | Poptrap cont -> branch ctx cont
  | Cond (x, c1, c2) ->
      let c =
        match tested_param ctx pc with
        | Some _ -> test_name x
        | None -> i1_of_bool ctx.b (as_int ctx x)
      in
      let l1 = edge ctx c1 in
      let l2 = edge ctx c2 in
      emitf ctx.b "br i1 %s, label %%%s, label %%%s" c l1 l2
  | Switch (x, conts) ->
      let i = untag ctx.b (as_int ctx x) in
      let labels = Array.map conts ~f:(fun c -> edge ctx c) in
      let n = Array.length labels in
      emitf
        ctx.b
        "switch iW %s, label %%%s [ %s ]"
        i
        labels.(n - 1)
        (String.concat
           ~sep:" "
           (List.init ~len:(n - 1) ~f:(fun j ->
                Printf.sprintf "iW %d, label %%%s" j labels.(j))))
  | Pushtrap (cont, x, handler) ->
      branch ctx cont;
      let h = Addr.Hashtbl.find ctx.handlers pc in
      switch_to ctx.b h;
      ignore (phi ctx h ~result:(local_name x) ~ty:vt);
      define ctx x Val (local_name x);
      branch ctx handler

(* A tail call: the last instruction of a block returning its result,
   outside any handler *)
let tail_call ctx (block : Code.block) traps =
  if not ctx.tailcc
  then None
  else
    let rec strip_events l =
      match l with
      | Event _ :: r -> strip_events r
      | _ -> l
    in
    match strip_events (List.rev block.body), block.branch, traps with
    | Let (x, Apply { f; args; exact }) :: rem, Return y, [] when Var.equal x y ->
        Some (List.rev rem, x, f, args, exact)
    | _ -> None

let translate_block ctx pc =
  let block = Addr.Map.find pc ctx.p.blocks in
  switch_to ctx.b (block_label pc);
  List.iter block.params ~f:(fun x ->
      let r = var_repr ctx x in
      ignore (phi ctx (block_label pc) ~result:(local_name x) ~ty:(lltype r));
      match Var.Hashtbl.find_opt ctx.assigned x, location ctx x with
      | Some a, _ -> emitf ctx.b "store %s %s, ptr %s" (lltype r) (local_name x) a
      | None, Some (Global _) -> define ctx x r (local_name x)
      | None, _ -> Var.Hashtbl.replace ctx.values x (local_name x));
  let traps = Addr.Hashtbl.find ctx.traps pc in
  if ctx.p.polling && Addr.Hashtbl.mem ctx.loop_headers pc then poll ctx traps;
  (let tail = tail_call ctx block traps in
   if
     List.exists block.body ~f:(fun i ->
         match i, tail with
         | Let (x, Apply _), Some (_, x', _, _, _) -> not (Var.equal x x')
         | Let (_, Apply _), None -> true
         | Let (_, Prim (Extern (name, _), _)), _ -> is_effect_primitive name
         | _ -> false)
   then check_stack ctx traps);
  let rec strip_events l =
    match l with
    | Event _ :: r -> strip_events r
    | _ -> l
  in
  match strip_events (List.rev block.body), block.branch with
  | Let (x, Prim (Extern (name, _), args)) :: rem, Return y
    when ctx.tailcc
         && List.is_empty traps
         && Var.equal x y
         && is_effect_primitive name
         && repr_equal ctx.ret Val ->
      translate_instrs ctx traps (List.rev rem);
      ignore (effect_call ctx traps name args ~tail:true)
  | _ -> (
      match tail_call ctx block traps with
      | Some (body, x, f, args, exact) ->
          translate_instrs ctx traps body;
          (match callee ctx x ~f ~exact with
          | Known g -> ctx.callees <- Var.Set.add g ctx.callees
          | Unknown -> ctx.raises_self <- true);
          let ret, raises, call = apply ctx x ~f ~args ~exact in
          if repr_equal ret ctx.ret
          then
            let r = ins ctx.b "musttail call %s" call in
            emitf ctx.b "ret %s %s" (lltype ret) r
          else
            let r = ins ctx.b "call %s" call in
            if raises && repr_equal ret Val then check_exn ~tail:true ctx traps r;
            return_value ctx ctx.ret (convert ctx ~from:ret ~into:ctx.ret r)
      | None ->
          translate_instrs ctx traps block.body;
          translate_last ctx pc traps block.branch)

(* The blocks of a function, in an order where each block comes after its
   dominators, and the handlers in scope in each of them *)
let function_blocks ctx pc =
  let order = ref [] in
  let active = Addr.Hashtbl.create 16 in
  let rec visit pc t =
    match Addr.Hashtbl.find_opt ctx.traps pc with
    | Some t' ->
        if Addr.Hashtbl.mem active pc then Addr.Hashtbl.replace ctx.loop_headers pc ();
        if List.length t <> List.length t'
        then failwith "llvm_of_ocaml: inconsistent exception handlers"
    | None ->
        Addr.Hashtbl.add ctx.traps pc t;
        Addr.Hashtbl.add active pc ();
        order := pc :: !order;
        let block = Addr.Map.find pc ctx.p.blocks in
        (match block.branch with
        | Return _ | Raise _ | Stop -> ()
        | Branch (pc', _) -> visit pc' t
        | Poptrap (pc', _) -> (
            match t with
            | _ :: t' -> visit pc' t'
            | [] -> failwith "llvm_of_ocaml: unbalanced exception handlers")
        | Cond (_, (pc1, _), (pc2, _)) ->
            visit pc1 t;
            visit pc2 t
        | Switch (_, conts) -> Array.iter conts ~f:(fun (pc', _) -> visit pc' t)
        | Pushtrap ((pc1, _), x, (pc2, _)) ->
            let h = Printf.sprintf "H%d" pc in
            Addr.Hashtbl.replace ctx.handlers pc h;
            visit pc1 ({ exn_var = x; handler = h } :: t);
            visit pc2 t);
        Addr.Hashtbl.remove active pc
  in
  visit pc [];
  List.rev !order

(* The definition of a function: [params] with their representations,
   then the environment *)
let translate_function p ~fn ~name ~linkage ~tailcc ~params ~env ~ret (pc, args) =
  let ctx =
    { p
    ; b = create ()
    ; fn
    ; tailcc
    ; env_var = Var.fresh ()
    ; locations = Var.Hashtbl.create 64
    ; values = Var.Hashtbl.create 64
    ; assigned = Var.Hashtbl.create 4
    ; ret
    ; traps = Addr.Hashtbl.create 16
    ; handlers = Addr.Hashtbl.create 4
    ; loop_headers = Addr.Hashtbl.create 4
    ; phis = String.Hashtbl.create 16
    ; position = None
    ; call_position = None
    ; raises_self = false
    ; callees = Var.Set.empty
    }
  in
  List.iter env ~f:(fun (x, loc) -> Var.Hashtbl.replace ctx.locations x loc);
  let add_local x =
    if not (Var.Hashtbl.mem ctx.locations x || Var.Hashtbl.mem p.globals x)
    then Var.Hashtbl.add ctx.locations x Local
  in
  List.iter params ~f:(fun (x, _) -> add_local x);
  let pcs = function_blocks ctx pc in
  List.iter pcs ~f:(fun pc ->
      let block = Addr.Map.find pc p.blocks in
      List.iter block.params ~f:add_local;
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, _) -> add_local x
          | Assign (x, _) ->
              add_local x;
              Var.Hashtbl.replace ctx.assigned x (Printf.sprintf "%%a%d" (Var.idx x))
          | Set_field _ | Offset_ref _ | Array_set _ | Event _ -> ());
      match block.branch with
      | Pushtrap (_, x, _) -> add_local x
      | Return _ | Raise _ | Stop | Branch _ | Cond _ | Switch _ | Poptrap _ -> ());
  (* Entry *)
  Var.Hashtbl.iter
    (fun x a ->
      let r = var_repr ctx x in
      Printf.bprintf ctx.b.allocas "  %s = alloca %s\n" a (lltype r);
      emitf ctx.b "store %s %s, ptr %s" (lltype r) (zero r) a)
    ctx.assigned;
  let param_texts =
    receive_params
      ctx.b
      (List.map params ~f:(fun (x, r) ->
           let own = var_repr ctx x in
           let name =
             if repr_equal own r then local_name x else Printf.sprintf "%%p%d" (Var.idx x)
           in
           lltype r, name))
      (vt, "%env")
  in
  List.iter params ~f:(fun (x, r) ->
      let own = var_repr ctx x in
      if repr_equal own r
      then
        match Var.Hashtbl.find_opt ctx.assigned x, location ctx x with
        | Some a, _ -> emitf ctx.b "store %s %s, ptr %s" (lltype r) (local_name x) a
        | None, Some (Global _) -> define ctx x r (local_name x)
        | None, _ -> Var.Hashtbl.replace ctx.values x (local_name x)
      else define ctx x r (Printf.sprintf "%%p%d" (Var.idx x)));
  if
    p.polling
    && tailcc
    && List.exists pcs ~f:(fun pc ->
        Option.is_some
          (tail_call ctx (Addr.Map.find pc p.blocks) (Addr.Hashtbl.find ctx.traps pc)))
  then poll ctx [];
  branch ctx (pc, args);
  List.iter pcs ~f:(fun pc -> translate_block ctx pc);
  (* The phi nodes *)
  String.Hashtbl.iter
    (fun l phis ->
      List.iter phis ~f:(fun ph ->
          match ph.incoming with
          | [] -> add_phi ctx.b l (Printf.sprintf "%s = freeze %s poison" ph.result ph.ty)
          | incoming ->
              add_phi
                ctx.b
                l
                (Printf.sprintf
                   "%s = phi %s %s"
                   ph.result
                   ph.ty
                   (String.concat
                      ~sep:", "
                      (List.map (List.rev incoming) ~f:(fun (v, pred) ->
                           Printf.sprintf "[ %s, %%%s ]" v pred))))))
    ctx.phis;
  Option.iter fn ~f:(fun f ->
      Var.Hashtbl.replace p.summaries f (ctx.raises_self, ctx.callees));
  let buf = p.funs in
  Printf.bprintf
    buf
    "define %s%s %s @%s(%s) #0 gc \"statepoint-example\" {\n"
    linkage
    (if tailcc then "tailcc" else "")
    (lltype ret)
    name
    (if Option.is_some fn then param_texts else "");
  output ctx.b buf;
  Buffer.add_string buf "}\n\n"
