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
open! Lw_wasm
open! Lw_rt
open! Lw_func

let value_func m name ~params ~locals body =
  add_func
    m
    { f_name = name
    ; f_type = { params = List.init ~len:params ~f:(fun _ -> I32); results = [ I32 ] }
    ; f_locals = List.init ~len:locals ~f:(fun _ -> I32)
    ; f_body = body
    }

let apply_functions mc n =
  let env = module_env mc in
  let m = mc.m in
  let f = 0 in
  let a i = Local_get (i + 1) in
  let fp = n + 1 in
  let i = n + 2 in
  let r = n + 3 in
  let arity e = arity_closinfo e in
  for k = 1 to n - 1 do
    value_func
      m
      (Printf.sprintf "camlc_last%d_%d" n k)
      ~params:(n + 1)
      ~locals:0
      (List.init ~len:k ~f:a
      @ [ Local_get f; Local_get f; Load (I32_load, 0) ]
      @ [ Return_call_indirect (value_type (k + 1)) ])
  done;
  let slot j = [ Local_get fp; Load (I32_load, 4 * j) ] in
  let release = set_sp env [ Local_get fp; i32 (4 * (n + 1)); i32_add ] in
  let make_pap closure count args =
    closure
    @ count
    @ args
    @ call_v env "camlc_make_pap" 3
    @ [ Local_set r ]
    @ release
    @ [ Local_get r; Return ]
  in
  let rec dispatch k =
    if k = n
    then [ Unreachable ]
    else
      [ i32 n
      ; Local_get i
      ; i32_sub
      ; i32 k
      ; i32_eq
      ; If
          ( None
          , slot 0
            @ List.concat
                (List.init ~len:n ~f:(fun l ->
                     if l < k
                     then
                       [ Local_get fp; Local_get i; i32 2; i32_shl; i32_add ]
                       @ [ Load (I32_load, 4 * (l + 1)) ]
                     else [ val_unit ]))
            @ [ Return_call (Printf.sprintf "camlc_last%d_%d" n k) ]
          , [] )
      ]
      @ dispatch (k + 1)
  in
  value_func
    m
    (Printf.sprintf "camlc_apply%d_slow" n)
    ~params:(n + 1)
    ~locals:3
    (get_sp env
    @ [ i32 (4 * (n + 1)); i32_sub; Local_tee fp ]
    @ stack_limit env
    @ [ i32_lt_u; If (None, call_v env "camlc_stack_overflow" 0 @ [ Return ], []) ]
    @ set_sp env [ Local_get fp ]
    @ List.concat
        (List.init ~len:(n + 1) ~f:(fun j ->
             [ Local_get fp; Local_get j; Store (I32_store, 4 * j) ]))
    @ arity [ Local_get f ]
    @ [ i32 n
      ; i32_gt_s
      ; If (None, make_pap [ Local_get f ] [ i32 n ] [ Local_get fp; i32 4; i32_add ], [])
      ]
    @ [ Local_get fp; i32 n ]
    @ call_v env "camlc_apply_prefix" 2
    @ [ Local_tee i
      ; i32 0
      ; i32_lt_s
      ; If (None, release @ make_exception_result (slot 0) @ [ Return ], [])
      ]
    @ arity (slot 0)
    @ [ i32 n
      ; Local_get i
      ; i32_sub
      ; i32_gt_s
      ; If
          ( None
          , make_pap
              (slot 0)
              [ i32 n; Local_get i; i32_sub ]
              [ Local_get fp; Local_get i; i32 1; i32_add; i32 2; i32_shl; i32_add ]
          , [] )
      ]
    @ release
    @ dispatch 1);
  value_func
    m
    (Printf.sprintf "camlc_apply%d" n)
    ~params:(n + 1)
    ~locals:0
    (arity [ Local_get f ]
    @ [ i32 n
      ; i32_eq
      ; If
          ( None
          , List.init ~len:n ~f:a
            @ [ Local_get f; Local_get f; Load (I32_load, 0) ]
            @ [ Return_call_indirect (value_type (n + 1)) ]
          , [] )
      ]
    @ [ Local_get f ]
    @ List.init ~len:n ~f:a
    @ [ Return_call (Printf.sprintf "camlc_apply%d_slow" n) ])

let cps_apply_functions mc m =
  let env = module_env mc in
  let n = m - 1 in
  let a i = Local_get (i + 1) in
  let k = Local_get (n + 1) in
  let args = List.init ~len:n ~f:a in
  let all = (Local_get 0 :: args) @ [ k ] in
  let check_overflow p words =
    get_sp env
    @ [ i32 (4 * words); i32_sub; Local_tee p ]
    @ stack_limit env
    @ [ i32_lt_u; If (None, call_v env "camlc_stack_overflow" 0 @ [ Return ], []) ]
    @ set_sp env [ Local_get p ]
  in
  let direct = Printf.sprintf "camlc_direct_k%d" n in
  (if not (has_func mc.m direct)
   then
     let ks = n + 2 in
     let r = n + 3 in
     let kk = n + 4 in
     value_func
       mc.m
       direct
       ~params:(n + 2)
       ~locals:3
       (check_overflow ks 1
       @ [ Local_get ks; k; Store (I32_store, 0) ]
       @ args
       @ [ Local_get 0; Local_get 0; Load (I32_load, 0) ]
       @ [ Call_indirect (value_type (n + 1)); Local_set r ]
       @ set_sp env [ Local_get ks; i32 4; i32_add ]
       @ is_exception_result [ Local_get r ]
       @ [ If (None, [ Local_get r; Return ], []) ]
       @ [ Local_get r; Local_get ks; Load (I32_load, 0); Local_tee kk ]
       @ [ Local_get kk; Load (I32_load, 0); Return_call_indirect (value_type 2) ]));
  let call_cps = Printf.sprintf "camlc_call_cps%d" m in
  let c = n + 2 in
  value_func
    mc.m
    call_cps
    ~params:(n + 2)
    ~locals:1
    ([ Local_get 0; Load (I32_load, 8); Local_tee c ]
    @ [ Global_get (got_func mc.m "camlc_no_cps"); i32_ne ]
    @ [ If
          ( None
          , args
            @ [ k; Local_get 0; Local_get c; Return_call_indirect (value_type (m + 1)) ]
          , [] )
      ]
    @ all
    @ [ Return_call direct ]);
  let slow = Printf.sprintf "camlc_apply_cps%d_slow" m in
  let p = n + 2 in
  let r = n + 3 in
  value_func
    mc.m
    slow
    ~params:(n + 2)
    ~locals:2
    (thread env
    @ thread env
    @ [ Load (I32_load, cps_depth_offset)
      ; i32 1
      ; i32_sub
      ; Store (I32_store, cps_depth_offset)
      ]
    @ thread env
    @ [ Load (I32_load, cps_depth_offset)
      ; i32 0
      ; i32_lt_s
      ; If
          ( None
          , Hint false
            :: List.concat
                 (List.init ~len:m ~f:(fun i ->
                      thread env
                      @ [ Local_get (i + 1)
                        ; Store (I32_store, bounce_args_offset + (4 * i))
                        ]))
            @ [ Local_get 0; i32 m ]
            @ call_v env "camlc_cps_bounce" 2
            @ [ Return ]
          , [] )
      ]
    @ check_overflow p m
    @ List.concat
        (List.init ~len:m ~f:(fun i ->
             [ Local_get p; Local_get (i + 1); Store (I32_store, 4 * i) ]))
    @ [ Local_get 0; i32 n; Local_get p ]
    @ call_v env "camlc_applyv_cps" 3
    @ [ Local_set r ]
    @ set_sp env [ Local_get p; i32 (4 * m); i32_add ]
    @ [ Local_get r ]);
  value_func
    mc.m
    (Printf.sprintf "camlc_apply_cps%d" m)
    ~params:(n + 2)
    ~locals:0
    (arity_closinfo [ Local_get 0 ]
    @ [ i32 n; i32_eq; If (None, all @ [ Return_call call_cps ], []) ]
    @ all
    @ [ Return_call slow ])

let missing_primitives data =
  let m = data.Lw_data.m in
  let env = { m; locals = { next = 0; types = [] } } in
  List.concat_map (List.rev m.primitives) ~f:(fun (name, arity) ->
      let fallback = "camlc_missing$" ^ name in
      let got = got_func m name in
      add_func
        m
        { f_name = fallback
        ; f_type = primitive_type arity
        ; f_locals = []
        ; f_body =
            Lw_data.address (Lw_data.c_string data (name ^ " not implemented"))
            @ call env "caml_failwith" [ I32 ] []
            @ [ Unreachable ]
        };
      [ Global_get got; i32 1; i32_add; i32 1; i32_le_u ]
      @ [ If
            ( None
            , [ Global_get table_base; i32 (elem m fallback); i32_add; Global_set got ]
            , [] )
        ])

let data_relocs data =
  let m = data.Lw_data.m in
  let missing = missing_primitives data in
  add_func
    m
    { f_name = "__wasm_apply_data_relocs"
    ; f_type = { params = []; results = [] }
    ; f_locals = []
    ; f_body =
        missing
        @ List.concat_map (List.rev m.relocs) ~f:(fun (off, reloc, addend) ->
            [ Global_get memory_base ]
            @ (match reloc with
              | Reloc_data o -> [ Global_get memory_base; i32 o; i32_add ]
              | Reloc_table f -> [ Global_get table_base; i32 (elem m f); i32_add ]
              | Reloc_global g -> [ Global_get g ])
            @ (if Int32.equal addend 0l then [] else [ I32_const addend; i32_add ])
            @ [ Store (I32_store, off) ])
    };
  export m "__wasm_apply_data_relocs" (`Func "__wasm_apply_data_relocs")

let f
    (p : program)
    ?(program = false)
    ?(interfaces = [])
    ~global_flow_data
    ~deadcode_sentinel
    ~in_cps
    ~trampolined_calls
    ?(toplevel_chunk_size = 2000)
    closures =
  let { Generate.out
      ; facts
      ; global_flow_info
      ; closures
      ; globals = _
      ; global_list
      ; constants
      ; functions
      ; functions_max_arity
      ; data_refs = _
      } =
    Generate.prepare
      p
      ~mode:`Plugin
      ~global_flow_data
      ~deadcode_sentinel
      ~debug_info:false
      ~in_cps
      ~trampolined_calls
      closures
  in
  let m = create () in
  declare_bases m;
  let data = Lw_data.create m in
  let mc =
    { m
    ; data
    ; out
    ; statics = Var.Hashtbl.create 1024
    ; global_offsets = Var.Hashtbl.create 1024
    }
  in
  List.iter global_list ~f:(fun x ->
      Var.Hashtbl.replace mc.global_offsets x (Lw_data.words data [ W_int 1l ]));
  Var.Hashtbl.iter
    (fun x c ->
      Var.Hashtbl.replace
        mc.statics
        x
        (match c with
        | Tuple (tag, [||], _, _) -> S_atom tag
        | _ -> S_word (Lw_data.constant data c)))
    constants;
  Var.Map.iter
    (fun f (info : Closure_conversion.closure) ->
      match info.functions with
      | (f0, _) :: _
        when Var.equal f f0
             && List.is_empty info.free_variables
             && not (Var.Set.mem f out.cps_sides) ->
          List.iter (static_closure mc info.functions) ~f:(fun (g, s) ->
              Var.Hashtbl.replace mc.statics g s)
      | _ -> ())
    closures;
  Var.Hashtbl.iter
    (fun x (d, _) ->
      match Var.Hashtbl.find_opt mc.statics d with
      | Some s -> Var.Hashtbl.replace mc.statics x s
      | None -> ())
    global_flow_info.Global_flow.info_cps_closures;
  Var.Hashtbl.iter
    (fun x _ ->
      if not (Var.Hashtbl.mem mc.statics x)
      then failwith (Format.asprintf "c_of_ocaml: no static data for %a" Var.print x))
    out.statics;
  List.iter functions ~f:(fun (f, params, cont, env, static_env) ->
      translate_function
        mc
        facts
        global_flow_info
        p.blocks
        closures
        ~fn:(Some f)
        ~name:(fun_name mc f)
        ~params
        ~param_reprs:(Var.Hashtbl.find out.fun_reprs f)
        ~env
        ~static_env
        ~source_name:(Var.get_name f)
        ~raises:(Var.Set.mem f out.raising)
        cont);
  let entry_name = "camlc_plugin_program" in
  let toplevel_name = if program then "camlc_program_toplevel" else entry_name in
  let translate_toplevel ~name blocks pc =
    translate_function
      mc
      facts
      global_flow_info
      blocks
      closures
      ~fn:None
      ~name
      ~params:[]
      ~param_reprs:[]
      ~env:[]
      ~static_env:true
      ~source_name:None
      ~raises:true
      (pc, [])
  in
  (match
     C_toplevel.toplevel_chunks
       out
       facts
       global_flow_info
       closures
       p.blocks
       ~toplevel_chunk_size
       ~free_pc:p.free_pc
       p.start
   with
  | [] -> translate_toplevel ~name:toplevel_name p.blocks p.start
  | chunks ->
      List.iter chunks ~f:(fun (name, pc, blocks) -> translate_toplevel ~name blocks pc);
      let n = List.length chunks in
      value_func
        m
        toplevel_name
        ~params:0
        ~locals:1
        (List.concat
           (List.mapi chunks ~f:(fun i (name, _, _) ->
                if i = n - 1
                then [ Return_call name ]
                else
                  [ Call name; Local_tee 0 ]
                  @ is_exception_result [ Local_get 0 ]
                  @ [ If (None, [ Local_get 0; Return ], []) ]))));
  if program
  then
    value_func
      m
      entry_name
      ~params:0
      ~locals:1
      ([ Call toplevel_name; Local_set 0 ]
      @ is_exception_result [ Local_get 0 ]
      @ [ If
            ( None
            , extract_exception [ Local_get 0 ]
              @ call (module_env mc) "caml_fatal_uncaught_exception" [ I32 ] []
              @ [ Unreachable ]
            , [] )
        ; Local_get 0
        ]);
  IntSet.iter (fun n -> apply_functions mc n) out.apply_arities;
  IntSet.iter (fun m -> cps_apply_functions mc m) out.cps_apply_arities;
  let open Lw_data in
  let globals_table =
    table
      data
      (List.map global_list ~f:(fun x -> W_addr (Var.Hashtbl.find mc.global_offsets x)))
  in
  let static_table = table data (List.rev_map data.static_list ~f:(fun o -> W_addr o)) in
  let strings l = table data (List.map l ~f:(fun s -> W_addr (c_string data s))) in
  let defined, imported = Generate.units p in
  let units = strings defined in
  let imports = strings imported in
  let interfaces = strings (List.concat_map interfaces ~f:(fun (n, crc) -> [ n; crc ])) in
  let plugin =
    words
      data
      [ W_addr globals_table
      ; W_addr static_table
      ; W_addr units
      ; W_addr imports
      ; W_addr interfaces
      ; W_int (if double_translation () then 1l else 0l)
      ; W_int (Int32.of_int functions_max_arity)
      ; W_fun entry_name
      ]
  in
  let env = module_env mc in
  value_func
    m
    "camlc_plugin_init"
    ~params:0
    ~locals:0
    (address plugin
    @ [ Return_call
          (import_func m "camlc_load_plugin" { params = [ I32 ]; results = [ I32 ] })
      ]);
  ignore env;
  export m "camlc_plugin_init" (`Func "camlc_plugin_init");
  let entry = words data [ W_fun "camlc_plugin_init" ] in
  export m "ocaml_emcc_plugin_entry" (`Global entry);
  add_func
    m
    { f_name = "__wasm_call_ctors"
    ; f_type = { params = []; results = [] }
    ; f_locals = []
    ; f_body = []
    };
  export m "__wasm_call_ctors" (`Func "__wasm_call_ctors");
  data_relocs data;
  encode m
