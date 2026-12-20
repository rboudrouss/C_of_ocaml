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

(* The functions of the applications ([camll_applyN], the partial
   applications, [camll_call_exact]) and the IR prelude *)

open! Stdlib
open! Ll_ir

let gc = "#0 gc \"statepoint-example\""

let args_list n prefix = List.init ~len:n ~f:(fun i -> Printf.sprintf "%s%d" prefix i)

let arity b f =
  let ci = ins b "load iW, ptr addrspace(1) %s" (field_addr b f 1) in
  ins b "ashr iW %s, %d" ci ((8 * word_size ()) - 8)

let finish b buf =
  output b buf;
  Buffer.add_string buf "}\n\n"

(* The arguments [a0], [a1]... as parameters of a function, loaded if
   extra *)
let params b n = receive_params b (List.map (args_list n "%a") ~f:(fun a -> vt, a))

let typed l = List.map l ~f:(fun v -> vt, v)

(* [camll_applyN a0 ... aN-1 f]: [f] applied to [N] arguments *)
let apply buf n =
  let b = create () in
  let args = args_list n "%a" in
  let ptext = params b n (vt, "%f") in
  let ar = arity b "%f" in
  let c = ins b "icmp eq iW %s, %d" ar n in
  emitf b "br i1 %s, label %%exact, label %%slow, !prof !1" c;
  switch_to b "exact";
  let code = ins b "load ptr, ptr addrspace(1) %%f" in
  let r =
    ins b "musttail call tailcc %s %s(%s)" vt code (pass_args b (typed args) (vt, "%f"))
  in
  emitf b "ret %s %s" vt r;
  switch_to b "slow";
  emitf
    b
    "switch iW %s, label %%partial [ %s ]"
    ar
    (String.concat
       ~sep:" "
       (List.init ~len:(n - 1) ~f:(fun k ->
            Printf.sprintf "iW %d, label %%over%d" (k + 1) (k + 1))));
  for k = 1 to n - 1 do
    switch_to b (Printf.sprintf "over%d" k);
    let first, rest = List.take k args in
    let code = ins b "load ptr, ptr addrspace(1) %%f" in
    let r =
      ins b "call tailcc %s %s(%s)" vt code (pass_args b (typed first) (vt, "%f"))
    in
    let ri = to_int b r in
    let e = ins b "icmp eq iW %s, 2" (ins b "and iW %s, 3" ri) in
    emitf b "br i1 %s, label %%exn%d, label %%next%d, !prof !0" e k k;
    switch_to b (Printf.sprintf "exn%d" k);
    emitf b "ret %s %s" vt r;
    switch_to b (Printf.sprintf "next%d" k);
    let r' =
      ins
        b
        "musttail call tailcc %s @camll_apply%d(%s)"
        vt
        (n - k)
        (pass_args b (typed rest) (vt, r))
    in
    emitf b "ret %s %s" vt r'
  done;
  switch_to b "partial";
  let a = alloca b (Printf.sprintf "[%d x %s]" n vt) in
  List.iteri args ~f:(fun i x ->
      emitf b "store %s %s, ptr %s" vt x (ins b "getelementptr %s, ptr %s, iW %d" vt a i));
  let sp = ins b "call ptr @llvm.stacksave.p0()" in
  emitf b "store ptr %s, ptr %s" sp (ins b "load ptr, ptr %s" (tls b "camll_running"));
  let r = ins b "call %s @camll_apply_slow(%s %%f, iW %d, ptr %s)" vt vt n a in
  emitf b "ret %s %s" vt r;
  Printf.bprintf buf "define internal tailcc %s @camll_apply%d(%s) %s {\n" vt n ptext gc;
  finish b buf

(* The code of a partial application of arity [m] left: the function is
   applied to the arguments of the closure, then to the [m] arguments *)
let pap buf ~max_arity m =
  let b = create () in
  let args = args_list m "%a" in
  let ptext = params b m (vt, "%self") in
  (* The code pointer and the closure info, the code pointer again for an
     arity of 2 or more, the function, its arguments *)
  let start = if m >= 2 then 3 else 2 in
  let f = load_field b "%self" start in
  let n = ins b "sub iW %s, %d" (wosize b "%self") (start + 1) in
  let cases = List.init ~len:(max_arity - m) ~f:(fun k -> k + 1) in
  emitf
    b
    "switch iW %s, label %%default [ %s ]"
    n
    (String.concat
       ~sep:" "
       (List.map cases ~f:(fun k -> Printf.sprintf "iW %d, label %%n%d" k k)));
  List.iter cases ~f:(fun k ->
      switch_to b (Printf.sprintf "n%d" k);
      let given = List.init ~len:k ~f:(fun i -> load_field b "%self" (start + 1 + i)) in
      let code = ins b "load ptr, ptr addrspace(1) %s" f in
      let r =
        ins
          b
          "musttail call tailcc %s %s(%s)"
          vt
          code
          (pass_args b (typed (given @ args)) (vt, f))
      in
      emitf b "ret %s %s" vt r);
  switch_to b "default";
  emit b "unreachable";
  Printf.bprintf buf "define internal tailcc %s @camll_pap%d(%s) %s {\n" vt m ptext gc;
  finish b buf

(* The applications of the handlers and of the functions resuming the
   continuations, called by the runtime *)
let effect_apply buf =
  List.iter [ 1; 3 ] ~f:(fun n ->
      let b = create () in
      let args = List.init ~len:n ~f:(fun i -> vt, Printf.sprintf "%%a%d" i) in
      let params = receive_params b args (vt, "%f") in
      let r =
        ins
          b
          "musttail call tailcc %s @camll_apply%d(%s)"
          vt
          n
          (pass_args b args (vt, "%f"))
      in
      emitf b "ret %s %s" vt r;
      Printf.bprintf
        buf
        "define tailcc %s @camll_effect_apply%d(%s) #0 gc \"statepoint-example\" {\n"
        vt
        n
        params;
      finish b buf)

(* [camll_call_exact f n args], called by the runtime *)
let call_exact buf ~max_arity =
  let b = create () in
  emitf
    b
    "switch iW %%n, label %%default [ %s ]"
    (String.concat
       ~sep:" "
       (List.init ~len:max_arity ~f:(fun k ->
            Printf.sprintf "iW %d, label %%n%d" (k + 1) (k + 1))));
  for k = 1 to max_arity do
    switch_to b (Printf.sprintf "n%d" k);
    let args =
      List.init ~len:k ~f:(fun i ->
          ins b "load %s, ptr %s" vt (ins b "getelementptr %s, ptr %%args, iW %d" vt i))
    in
    let code = ins b "load ptr, ptr addrspace(1) %%f" in
    let r = ins b "call tailcc %s %s(%s)" vt code (pass_args b (typed args) (vt, "%f")) in
    emitf b "ret %s %s" vt r
  done;
  switch_to b "default";
  emit b "unreachable";
  Printf.bprintf
    buf
    "define %s @camll_call_exact(%s %%f, iW %%n, ptr %%args) %s {\n"
    vt
    vt
    gc;
  finish b buf

(* The runtime is linked statically: on x86, its thread-local variables are
   at constant offsets from the thread pointer, rather than offsets loaded
   from the GOT which LLVM keeps in callee-saved registers *)
let tls_model s =
  match !Ll_target.tls with
  | Ll_target.Direct ->
      Str.global_replace
        (Str.regexp_string "thread_local(initialexec)")
        "thread_local(localexec)"
        s
  | Aarch64_thread_pointer | Call -> s

let prelude () =
  let w = word_size () in
  List.fold_left
    [ "$WS", w ]
    ~init:
      (Str.global_replace
         (Str.regexp_string "$CLOSINFO1")
         (word_literal (Int64.add (Int64.shift_left 1L ((8 * w) - 8)) 5L))
         {|declare ptr @llvm.stacksave.p0()
declare i16 @llvm.bswap.i16(i16)
declare i32 @llvm.bswap.i32(i32)
declare i64 @llvm.bswap.i64(i64)

@caml_state = external thread_local(initialexec) global ptr
@camll_args = external thread_local(initialexec) global [256 x i64]
@camll_running = external thread_local(initialexec) global ptr
@camll_stack_limit = external thread_local(initialexec) global iW
@caml_global_data = external global ptr addrspace(1)
@caml_int64_ops = external global i8
@caml_int32_ops = external global i8
@caml_nativeint_ops = external global i8

declare ptr addrspace(1) @caml_atom(iW) #3
declare void @camll_alloc_gc(iW)
declare ptr addrspace(1) @camll_alloc_shr(iW, iW)
declare void @caml_initialize(ptr addrspace(1), ptr addrspace(1))
declare void @caml_modify(ptr addrspace(1), ptr addrspace(1))
declare void @camll_modify(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_raise_zero_divide()
declare ptr addrspace(1) @camll_raise_bound_error()
declare ptr addrspace(1) @camll_alloc_stack(ptr addrspace(1), ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_poll()
declare void @camll_bt_call(ptr)
declare void @camll_bt_raise(ptr addrspace(1), ptr, i32)
declare ptr addrspace(1) @camll_raise_stack_overflow()
declare void @camll_fatal_stack_overflow() noreturn
declare iW @llvm.read_register.iW(metadata)
declare ptr addrspace(1) @camll_apply_slow(ptr addrspace(1), iW, ptr)
declare ptr addrspace(1) @camll_string_concat(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_format_int(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_create_bytes(ptr addrspace(1))
declare ptr addrspace(1) @camll_int_of_string(ptr addrspace(1))
declare ptr addrspace(1) @camll_compare(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_equal(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_notequal(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_lessthan(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_lessequal(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_greaterthan(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_greaterequal(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_oo_cache_id()
declare ptr addrspace(1) @camll_get_cached_method(ptr addrspace(1), ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_alloc_dummy_function(ptr addrspace(1), ptr addrspace(1))
declare ptr addrspace(1) @camll_ml_gc_ramp_up(ptr addrspace(1))
declare ptr addrspace(1) @camll_domain_spawn(ptr addrspace(1), ptr addrspace(1))
declare void @camll_fatal_uncaught(ptr addrspace(1)) noreturn

; The allocations: calls of an allocation function for the optimizations
; of LLVM (it removes those whose block is not used), then of [camll_alloc]
; (see llvm_of_ocaml.ml)
declare noalias ptr addrspace(1) @camll_alloc_fn(iW, iW) #4

define ptr addrspace(1) @camll_alloc(iW %wosize, iW %hd) #2 gc "statepoint-example" {
entry:
  %dsp = call ptr @camll_tls.caml_state()
  %ds = load ptr, ptr %dsp
  %ypp = getelementptr inbounds i8, ptr %ds, iW 8
  %yp = load ptr, ptr %ypp
  %bytes = mul iW %wosize, $WS
  %neg = sub iW -$WS, %bytes
  %np = getelementptr i8, ptr %yp, iW %neg
  store ptr %np, ptr %ypp
  %lim = load atomic iW, ptr %ds monotonic, align $WS
  %npi = ptrtoint ptr %np to iW
  %c = icmp ult iW %npi, %lim
  br i1 %c, label %gc, label %ok, !prof !0
gc:
  %sp = call ptr @llvm.stacksave.p0()
  %fiberp = call ptr @camll_tls.camll_running()
  %fiber = load ptr, ptr %fiberp
  store ptr %sp, ptr %fiber
  call void @camll_alloc_gc(iW %wosize)
  %yp2 = load ptr, ptr %ypp
  br label %ok
ok:
  %p = phi ptr [ %np, %entry ], [ %yp2, %gc ]
  store iW %hd, ptr %p, !tbaa !4
  %pi = ptrtoint ptr %p to iW
  %vi = add iW %pi, $WS
  %v0 = inttoptr iW %vi to ptr addrspace(1)
  ; opaque: LLVM would compare the address of the block before a GC moves it
  %v = call ptr addrspace(1) asm "", "=r,0"(ptr addrspace(1) %v0) #3
  ret ptr addrspace(1) %v
}

; The closure raising its argument (for the runtime)
define internal tailcc ptr addrspace(1) @camll_raise_arg(ptr addrspace(1) %exn, ptr addrspace(1) %env) #0 gc "statepoint-example" {
entry:
  %r = getelementptr i8, ptr addrspace(1) %exn, iW 2
  ret ptr addrspace(1) %r
}

@camll_raise_closure_block = internal constant <{ iW, ptr, iW }> <{ iW 3063, ptr @camll_raise_arg, iW $CLOSINFO1 }>, align 8
@camll_raise_closure = constant ptr addrspace(1) addrspacecast (ptr getelementptr inbounds (i8, ptr @camll_raise_closure_block, iW $WS) to ptr addrspace(1))

define internal void @camll_modify_field(ptr addrspace(1) %fp, ptr addrspace(1) %v) #2 {
entry:
  %vi = ptrtoint ptr addrspace(1) %v to iW
  %oldv = load ptr addrspace(1), ptr addrspace(1) %fp
  %old = ptrtoint ptr addrspace(1) %oldv to iW
  %both = and iW %vi, %old
  %li = and iW %both, 1
  %ints = icmp ne iW %li, 0
  br i1 %ints, label %store, label %check
check:
  %dsp = call ptr @camll_tls.caml_state()
  %ds = load ptr, ptr %dsp
  %ysp = getelementptr inbounds i8, ptr %ds, iW 16
  %ysi = load iW, ptr %ysp
  %ys = inttoptr iW %ysi to ptr addrspace(1)
  %yep = getelementptr inbounds i8, ptr %ds, iW 24
  %yei = load iW, ptr %yep
  %ye = inttoptr iW %yei to ptr addrspace(1)
  %y1 = icmp ult ptr addrspace(1) %fp, %ye
  %y2 = icmp ugt ptr addrspace(1) %fp, %ys
  %young = and i1 %y1, %y2
  br i1 %young, label %store, label %slow
store:
  store ptr addrspace(1) %v, ptr addrspace(1) %fp
  ret void
slow:
  call void @camll_modify(ptr addrspace(1) %fp, ptr addrspace(1) %v) #1
  ret void
}

|})
    ~f:(fun s (k, v) -> Str.global_replace (Str.regexp_string k) (string_of_int v) s)
  |> tls_model

(* The wrappers calling the C primitives which may raise: [camll_ccallN f
   a1 ... aN], and [camll_ccallv f argv n] for more arguments *)
let c_wrappers () =
  let wrapper name params call =
    let params = String.concat ~sep:", " params in
    if not !Ll_target.unwind
    then Printf.sprintf "declare ptr addrspace(1) @%s(%s)\n" name params
    else
      Printf.sprintf
        {|define ptr addrspace(1) @%s(%s) noinline personality ptr @__gcc_personality_v0 {
entry:
  %%ae = load iW, ptr @camll_async_exn
  %%p = icmp ne iW %%ae, 1
  br i1 %%p, label %%async, label %%call, !prof !0
async:
  %%r0 = call ptr addrspace(1) @camll_take_async_exn()
  ret ptr addrspace(1) %%r0
call:
  %%r = invoke ptr addrspace(1) %s to label %%ok unwind label %%exn
ok:
  ret ptr addrspace(1) %%r
exn:
  %%l = landingpad { ptr, i32 } cleanup
  %%ra = call ptr @llvm.addressofreturnaddress.p0()
  %%e = call ptr addrspace(1) @camll_caught(ptr %%ra)
  ret ptr addrspace(1) %%e
}
|}
        name
        params
        call
  in
  let args n = List.init ~len:n ~f:(fun i -> Printf.sprintf "ptr addrspace(1) %%a%d" i) in
  String.concat
    ~sep:""
    ((if !Ll_target.unwind
      then
        [ {|@camll_async_exn = external thread_local(initialexec) global iW
declare ptr addrspace(1) @camll_take_async_exn()
declare ptr addrspace(1) @camll_caught(ptr)
declare ptr addrspace(1) @camll_ccallv_root(ptr, ptr, i32)
declare i32 @__gcc_personality_v0(...)
declare ptr @llvm.addressofreturnaddress.p0()
|}
        ]
      else [])
    @ List.init ~len:6 ~f:(fun n ->
        wrapper
          (Printf.sprintf "camll_ccall%d" n)
          ("ptr %f" :: args n)
          (Printf.sprintf "%%f(%s)" (String.concat ~sep:", " (args n))))
    @ [ wrapper
          "camll_ccallv"
          [ "ptr %f"; "ptr %argv"; "i32 %n" ]
          "@camll_ccallv_root(ptr %f, ptr %argv, i32 %n)"
      ])
  |> tls_model

(* The address of each thread-local variable, never kept across calls when
   the thread pointer is in a register (see [Ll_target.tls]) *)
let tls_helpers () =
  String.concat
    ~sep:""
    (List.map
       (List.filter Ll_target.tls_variables ~f:(fun name ->
            !Ll_target.portable
            || not (List.mem ~eq:String.equal name [ "camll_msg"; "camll_msg_n" ])))
       ~f:(fun name ->
         let body =
           match !Ll_target.tls with
           | Ll_target.Direct -> Printf.sprintf "  ret ptr @%s\n" name
           | Aarch64_thread_pointer ->
               Printf.sprintf
                 "  %%tp = call ptr asm sideeffect \"mrs $0, TPIDR_EL0\", \"=r\"() #1\n\
                 \  %%o = load iW, ptr @camll_tlsofs_%s, !invariant.load !8\n\
                 \  %%a = getelementptr i8, ptr %%tp, iW %%o\n\
                 \  ret ptr %%a\n"
                 name
           | Call ->
               Printf.sprintf "  %%a = call ptr @camll_tlsaddr_%s()\n  ret ptr %%a\n" name
         in
         let decl =
           match !Ll_target.tls with
           | Ll_target.Direct -> ""
           | Aarch64_thread_pointer ->
               Printf.sprintf "@camll_tlsofs_%s = external global iW\n" name
           | Call -> Printf.sprintf "declare ptr @camll_tlsaddr_%s() #1\n" name
         in
         Printf.sprintf "%sdefine internal ptr @camll_tls.%s() #2 {\n%s}\n" decl name body))

(* [camll_fiber_apply f x], called by the portable runtime at the bottom of
   the fibers *)
let fiber_apply buf =
  Printf.bprintf
    buf
    "define %s @camll_fiber_apply(%s %%f, %s %%x) %s {\n\
    \  %%r = call tailcc %s @camll_apply1(%s %%x, %s %%f)\n\
    \  ret %s %%r\n\
     }\n"
    vt
    vt
    vt
    gc
    vt
    vt
    vt
    vt

(* The runtime switches fibers then jumps to the closure to call, or, when
   portable, returns it with its arguments *)
let effect_declarations () =
  if !Ll_target.portable
  then
    "declare ptr addrspace(1) @camll_resume(ptr addrspace(1), ptr addrspace(1), ptr \
     addrspace(1), ptr addrspace(1))\n\
     declare ptr addrspace(1) @camll_perform(ptr addrspace(1), ptr addrspace(1))\n\
     declare ptr addrspace(1) @camll_reperform(ptr addrspace(1), ptr addrspace(1), ptr \
     addrspace(1))\n\
     @camll_msg_n = external thread_local(initialexec) global i64\n\
     @camll_msg = external thread_local(initialexec) global [3 x ptr addrspace(1)]\n"
    |> tls_model
  else
    String.concat
      ~sep:""
      (List.map
         [ "camll_resume", 4; "camll_perform", 2; "camll_reperform", 3 ]
         ~f:(fun (name, n) ->
           let regs, _ = split_args (List.init ~len:(n - 1) ~f:(fun _ -> vt, "")) in
           Printf.sprintf
             "declare tailcc %s @%s(%s)\n"
             vt
             name
             (String.concat ~sep:", " (List.map (regs @ [ vt, "" ]) ~f:fst))))

let epilogue () =
  Printf.sprintf
    "\nattributes #0 = { nounwind %s\"frame-pointer\"=\"none\" \"no-realign-stack\" }\n%s"
    (if !Ll_target.portable then "uwtable " else "")
    {|attributes #1 = { "gc-leaf-function" }
attributes #1 = { "gc-leaf-function" }
attributes #2 = { alwaysinline nounwind }
attributes #3 = { nounwind willreturn memory(none) "gc-leaf-function" }
attributes #4 = { nounwind willreturn allockind("alloc") "alloc-family"="camll" memory(inaccessiblemem: readwrite) }

!0 = !{!"branch_weights", i32 1, i32 2000}
!1 = !{!"branch_weights", i32 2000, i32 1}
!2 = !{!"camll"}
!3 = !{!"header", !2, i64 0}
!4 = !{!3, !3, i64 0}
!5 = !{!"bigarray", !2, i64 0}
!6 = !{!5, !5, i64 0}
!8 = !{}
|}
  ^ Printf.sprintf "!7 = !{!\"%s\\00\"}\n" (if word_size () = 8 then "rsp" else "esp")
