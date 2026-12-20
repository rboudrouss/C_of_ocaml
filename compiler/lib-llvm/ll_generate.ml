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


(* Translation of the intermediate code into LLVM IR, for the runtime of
   runtime/llvm (see compiler/lib-llvm/README.md) *)

open! Stdlib
open Code
open! Ll_ir
open! Ll_ctx

let global_data_size (p : program) =
  Addr.Map.fold
    (fun _ (block : Code.block) n ->
      List.fold_left block.body ~init:n ~f:(fun n i ->
          match i with
          | Let (_, Prim (Extern ("caml_register_global_by_index", _), [ _; Pc (Int i) ])) ->
              max n (Targetint.to_int_exn i + 1)
          | _ -> n))
    p.blocks
    16

let f (p : program) ~global_flow_data ~deadcode_sentinel ~debug_info closures =
  let global_flow_state, global_flow_info = global_flow_data in
  let out = Ll_data.create () in
  (* Toplevel values in globals: they are no longer free variables of the
     closures *)
  let globals = Var.Hashtbl.create 1024 in
  let global_list =
    Var.Set.elements (Globalize.f p (Structure.build_graph p.blocks p.start) closures)
  in
  List.iter global_list ~f:(fun x ->
      Var.Hashtbl.replace globals x (Printf.sprintf "camll_g%d" (Var.idx x)));
  (* Nor are the constants and the closed closures, static data *)
  let constants = Var.Hashtbl.create 1024 in
  let assigned = Var.Hashtbl.create 16 in
  Addr.Map.iter
    (fun _ (block : Code.block) ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Constant c) -> Var.Hashtbl.replace constants x c
          | Assign (x, _) -> Var.Hashtbl.replace assigned x ()
          | _ -> ()))
    p.blocks;
  Var.Hashtbl.iter (fun x () -> Var.Hashtbl.remove constants x) assigned;
  let closed = Var.Hashtbl.create 1024 in
  Var.Hashtbl.iter (fun x _ -> Var.Hashtbl.replace closed x ()) constants;
  let rec close_closures closures =
    Var.Map.iter
      (fun _ (info : Closure_conversion.closure) ->
        if List.is_empty info.free_variables
        then List.iter info.functions ~f:(fun (g, _) -> Var.Hashtbl.replace closed g ()))
      closures;
    let changed = ref false in
    let closures =
      Var.Map.map
        (fun (info : Closure_conversion.closure) ->
          let free_variables =
            List.filter info.free_variables ~f:(fun x ->
                not (Var.Hashtbl.mem globals x || Var.Hashtbl.mem closed x))
          in
          if List.length free_variables <> List.length info.free_variables
          then changed := true;
          { info with free_variables })
        closures
    in
    if !changed then close_closures closures else closures
  in
  let closures = close_closures closures in
  let facts = C_facts.compute_facts p closures in
  let functions =
    fold_closures p (fun name_opt params cont _ acc ->
        match name_opt with
        | Some f -> (f, params, cont) :: acc
        | None -> acc) []
  in
  Typing.reset ();
  C_primitives.register_typing_primitives ();
  Typing.register_prim "caml_gc_minor_words" ~unbox:false (Number (Float, Unboxed));
  Typing.prepare ~global_flow_state p;
  let fun_info = Call_graph_analysis.f p global_flow_info in
  let boxed =
    Var.Map.fold
      (fun _ (info : Closure_conversion.closure) acc -> info.free_variables @ acc)
      closures
      global_list
  in
  let typing ~unboxed_returns =
    Typing.f
      ~box_at_branches:true
      ~global_flow_state
      ~global_flow_info
      ~fun_info
      ~unboxed_returns
      ~deadcode_sentinel
      ~boxed
      p
  in
  let types = typing ~unboxed_returns:(fun _ -> false) in
  let allocated = BitSet.create () in
  Addr.Map.iter
    (fun _ (b : Code.block) ->
      List.iter b.body ~f:(function
        | Let (x, (Block _ | Closure _)) -> BitSet.set allocated (Var.idx x)
        | _ -> ()))
    p.blocks;
  let tested = BitSet.create () in
  let edge (pc, args) =
    let b = Addr.Map.find pc p.blocks in
    match b.branch with
    | Cond (x, _, _) ->
        List.iter2 b.params args ~f:(fun y a ->
            if Var.equal x y && BitSet.mem allocated (Var.idx a) then BitSet.set tested pc)
    | _ -> ()
  in
  Addr.Map.iter
    (fun _ (b : Code.block) ->
      match b.branch with
      | Branch c | Poptrap c -> edge c
      | Cond (_, c1, c2) ->
          edge c1;
          edge c2
      | Switch (_, conts) -> Array.iter conts ~f:edge
      | Pushtrap (c1, _, c2) ->
          edge c1;
          edge c2
      | Return _ | Raise _ | Stop -> ())
    p.blocks;
  let prog =
    { out
    ; funs = Buffer.create 1_000_000
    ; types
    ; facts
    ; global_flow_info
    ; closures
    ; blocks = p.blocks
    ; allocated
    ; tested
    ; globals
    ; statics = Var.Hashtbl.create 1024
    ; fun_names = Var.Hashtbl.create 1024
    ; fun_params = Var.Hashtbl.create 1024
    ; fun_ret = Var.Hashtbl.create 1024
    ; raising = Var.Set.empty
    ; summaries = Var.Hashtbl.create 1024
    ; apply_arities = IntSet.empty
    ; max_arity = 1
    ; primitives = String.Hashtbl.create 128
    ; debug_info
    ; polling = C_frame.uses_threads p || C_frame.uses_memprof p
    }
  in
  let set_signatures prog =
    List.iter functions ~f:(fun (f, params, _) ->
        (* Parameters known to be integers are values for the callers *)
        Var.Hashtbl.replace
          prog.fun_params
          f
          (List.map params ~f:(fun x ->
               let r = local_repr prog x in
               if repr_equal r Tag then Val else r));
        Var.Hashtbl.replace
          prog.fun_ret
          f
          (Option.value ~default:Val (type_repr (Typing.return_type prog.types f))))
  in
  List.iter functions ~f:(fun (f, params, _) ->
      let base =
        match Var.get_name f with
        | Some s -> "_" ^ sanitize s
        | None -> ""
      in
      Var.Hashtbl.replace prog.fun_names f (Printf.sprintf "camll_f%d%s" (Var.idx f) base);
      prog.max_arity <- max prog.max_arity (List.length params));
  set_signatures prog;
  (* The static data of the constants and the closed closures *)
  Var.Hashtbl.iter
    (fun x c -> Var.Hashtbl.replace prog.statics x (Ll_data.constant_value out c))
    constants;
  Var.Map.iter
    (fun f (info : Closure_conversion.closure) ->
      match info.functions with
      | (f0, _) :: _ when Var.equal f f0 && List.is_empty info.free_variables ->
          List.iter (Ll_func.static_closure prog info.functions) ~f:(fun (g, e) ->
              Var.Hashtbl.replace prog.statics g e)
      | _ -> ())
    closures;
  (* The values of predefined exceptions (the only constants of tag
     [Object_tag]) with constant arguments, such as [Failure "..."]: static
     data, as with flambda. Their arguments are immutable. *)
  let static_fields = Var.Hashtbl.create 1024 in
  Var.Hashtbl.iter
    (fun x c -> Var.Hashtbl.replace static_fields x (Ll_data.constant_field out c))
    constants;
  let exceptions = Var.Hashtbl.create 16 in
  Var.Hashtbl.iter
    (fun x c ->
      match c with
      | Tuple (248, _, _, _) -> Var.Hashtbl.replace exceptions x ()
      | _ -> ())
    constants;
  Addr.Map.iter
    (fun _ (block : Code.block) ->
      List.iter block.body ~f:(fun i ->
          match i with
          | Let (x, Block (0, a, _, _, _))
            when Array.length a >= 1
                 && Var.Hashtbl.mem exceptions a.(0)
                 && Array.for_all a ~f:(fun y -> Var.Hashtbl.mem static_fields y)
                 && not (Var.Hashtbl.mem assigned x) ->
              let name =
                Ll_data.static_block
                  out
                  ~constant:true
                  ~tag:0
                  (Array.to_list (Array.map a ~f:(fun y -> Var.Hashtbl.find static_fields y)))
              in
              Var.Hashtbl.replace prog.statics x (Ll_data.static_value name)
          | _ -> ()))
    p.blocks;
  (* The functions, translated a first time to find those which may raise,
     then again with these, and the unboxed results of the others *)
  let translate_all prog =
    List.iter functions ~f:(fun (f, params, cont) ->
        let info = Var.Map.find f closures in
        let startenv, positions = Ll_func.closure_layout info.Closure_conversion.functions in
        let k =
          let rec find l pos =
            match l, pos with
            | (g, _) :: _, pos :: _ when Var.equal g f -> pos
            | _ :: r, _ :: rpos -> find r rpos
            | _ -> assert false
          in
          find info.functions positions
        in
        let env =
          List.mapi info.free_variables ~f:(fun j x -> x, Env (startenv - k + j))
          @ List.map2 info.functions positions ~f:(fun (g, _) pos -> g, Sibling (pos - k))
        in
        Ll_func.translate_function
          prog
          ~fn:(Some f)
          ~name:(Var.Hashtbl.find prog.fun_names f)
          ~linkage:"internal "
          ~tailcc:true
          ~params:(List.combine params (Var.Hashtbl.find prog.fun_params f))
          ~env
          ~ret:(Var.Hashtbl.find prog.fun_ret f)
          cont);
    Ll_func.translate_function
      prog
      ~fn:None
      ~name:"camll_program"
      ~linkage:""
      ~tailcc:false
      ~params:[]
      ~env:[]
      ~ret:Val
      (p.start, []);

  in
  translate_all prog;
  let raising = ref Var.Set.empty in
  Var.Hashtbl.iter
    (fun f (self, _) -> if self then raising := Var.Set.add f !raising)
    prog.summaries;
  let changed = ref true in
  while !changed do
    changed := false;
    Var.Hashtbl.iter
      (fun f (_, callees) ->
        if (not (Var.Set.mem f !raising))
           && Var.Set.exists (fun g -> Var.Set.mem g !raising) callees
        then (
          raising := Var.Set.add f !raising;
          changed := true))
      prog.summaries
  done;
  let prog =
    { prog with
      funs = Buffer.create 1_000_000
    ; types = typing ~unboxed_returns:(fun f -> not (Var.Set.mem f !raising))
    ; raising = !raising
    ; summaries = Var.Hashtbl.create 1
    ; apply_arities = IntSet.empty
    }
  in
  set_signatures prog;
  translate_all prog;
  (* The applications *)
  let max_apply = IntSet.fold max prog.apply_arities 3 in
  let max_arity = max prog.max_arity max_apply in
  let helpers = Buffer.create 65536 in
  for n = 1 to max_apply do
    Ll_apply.apply helpers n
  done;
  for m = 1 to max_arity - 1 do
    Ll_apply.pap helpers ~max_arity m
  done;
  Ll_apply.call_exact helpers ~max_arity;
  if !Ll_target.portable then Ll_apply.fiber_apply helpers else Ll_apply.effect_apply helpers;
  (* The tables *)
  let tables = Buffer.create 4096 in
  Printf.bprintf tables "@camll_global_data_size = constant iW %d\n" (global_data_size p);
  Printf.bprintf tables "@camll_max_arity = constant iW %d\n" max_arity;
  Buffer.add_string tables (Ll_data.locations_table prog.out);
  (let str name s =
     Printf.bprintf
       tables
       "@%s = private unnamed_addr constant [%d x i8] %s\n"
       name
       (String.length s + 1)
       (Ll_ir.llstring (s ^ "\000"))
   in
   str "camll_stdlib_s0" !Ll_target.stdlib_default;
   Option.iter !Ll_target.stdlib_override ~f:(str "camll_stdlib_s1");
   Printf.bprintf
     tables
     "@camll_stdlib_paths = constant [2 x ptr] [ptr @camll_stdlib_s0, ptr %s]\n"
     (if Option.is_some !Ll_target.stdlib_override then "@camll_stdlib_s1" else "null"));
  Printf.bprintf
    tables
    "@camll_pap_code = constant [%d x ptr] [ %s ]\n"
    (max_arity + 1)
    (String.concat
       ~sep:", "
       (List.init ~len:(max_arity + 1) ~f:(fun m ->
            if m >= 1 && m < max_arity then Printf.sprintf "ptr @camll_pap%d" m else "ptr null")));
  Printf.bprintf
    tables
    "@camll_globals = constant [%d x ptr] [ %s ]\n"
    (List.length global_list + 1)
    (String.concat
       ~sep:", "
       (List.map global_list ~f:(fun x -> "ptr @" ^ Var.Hashtbl.find globals x) @ [ "ptr null" ]));
  List.iter global_list ~f:(fun x ->
      Printf.bprintf
        out.data
        "@%s = internal global %s %s\n"
        (Var.Hashtbl.find globals x)
        vt
        val_unit);
  let b = Buffer.create (Buffer.length prog.funs + Buffer.length out.data + 100_000) in
  Printf.bprintf b "; Generated by llvm_of_ocaml\ntarget datalayout = \"%s\"\n" (!Ll_target.datalayout ^ "-ni:1");
  Option.iter !Ll_target.triple ~f:(fun t -> Printf.bprintf b "target triple = \"%s\"\n" t);
  Buffer.add_char b '\n';
  Buffer.add_string b (Ll_apply.prelude ());
  Buffer.add_string b (Ll_apply.c_wrappers ());
  Buffer.add_string b (Ll_apply.effect_declarations ());
  Buffer.add_string b (Ll_apply.tls_helpers ());
  String.Hashtbl.iter (fun _ d -> Buffer.add_string b d; Buffer.add_char b '\n') out.decls;
  Buffer.add_char b '\n';
  Buffer.add_buffer b out.data;
  Buffer.add_char b '\n';
  Buffer.add_buffer b tables;
  Buffer.add_char b '\n';
  Buffer.add_buffer b prog.funs;
  Buffer.add_buffer b helpers;
  Buffer.add_string b (Ll_apply.epilogue ());
  (* The integers of the size of a word (strings have no W, see
     [Ll_ir.llstring]) *)
  Str.global_replace
    (Str.regexp "\\biW\\b")
    (if word_size () = 8 then "i64" else "i32")
    (Buffer.contents b)
