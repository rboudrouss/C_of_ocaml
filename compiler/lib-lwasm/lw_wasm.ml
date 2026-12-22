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

type valtype =
  | I32
  | I64
  | F32
  | F64

type functype =
  { params : valtype list
  ; results : valtype list
  }

type label = int

let label_counter = ref (1 lsl 40)

let fresh_label () =
  incr label_counter;
  !label_counter

type load =
  | I32_load
  | I64_load
  | F32_load
  | F64_load
  | I32_load8_s
  | I32_load8_u
  | I32_load16_s
  | I32_load16_u
  | I64_load32_s
  | I64_load32_u

type store =
  | I32_store
  | I64_store
  | F32_store
  | F64_store
  | I32_store8
  | I32_store16

type instr =
  | Block of label * valtype option * instr list
  | Loop of label * instr list
  | If of valtype option * instr list * instr list
  | Br of label
  | Br_if of label
  | Br_table of label list * label
  | Return
  | Unreachable
  | Drop
  | Select
  | Call of string
  | Return_call of string
  | Call_indirect of functype
  | Return_call_indirect of functype
  | Local_get of int
  | Local_set of int
  | Local_tee of int
  | Global_get of string
  | Global_set of string
  | Load of load * int
  | Store of store * int
  | I32_const of int32
  | I64_const of int64
  | F64_const of int64
  | Op of int
  | Op_fc of int
  | Hint of bool

let i32_eqz = Op 0x45

let i32_eq = Op 0x46

let i32_ne = Op 0x47

let i32_lt_s = Op 0x48

let i32_lt_u = Op 0x49

let i32_gt_s = Op 0x4a

let i32_gt_u = Op 0x4b

let i32_le_s = Op 0x4c

let i32_le_u = Op 0x4d

let i32_ge_s = Op 0x4e

let i32_ge_u = Op 0x4f

let i64_eqz = Op 0x50

let i64_eq = Op 0x51

let i64_ne = Op 0x52

let i64_lt_s = Op 0x53

let i64_gt_s = Op 0x55

let i64_le_s = Op 0x57

let i64_ge_s = Op 0x59

let f64_eq = Op 0x61

let f64_ne = Op 0x62

let f64_lt = Op 0x63

let f64_gt = Op 0x64

let f64_le = Op 0x65

let f64_ge = Op 0x66

let i32_add = Op 0x6a

let i32_sub = Op 0x6b

let i32_mul = Op 0x6c

let i32_div_s = Op 0x6d

let i32_div_u = Op 0x6e

let i32_rem_s = Op 0x6f

let i32_and = Op 0x71

let i32_or = Op 0x72

let i32_xor = Op 0x73

let i32_shl = Op 0x74

let i32_shr_s = Op 0x75

let i32_shr_u = Op 0x76

let i32_rotl = Op 0x77

let i64_add = Op 0x7c

let i64_sub = Op 0x7d

let i64_mul = Op 0x7e

let i64_div_s = Op 0x7f

let i64_rem_s = Op 0x81

let i64_and = Op 0x83

let i64_or = Op 0x84

let i64_xor = Op 0x85

let i64_shl = Op 0x86

let i64_shr_s = Op 0x87

let i64_shr_u = Op 0x88

let i64_rotl = Op 0x89

let f64_abs = Op 0x99

let f64_neg = Op 0x9a

let f64_ceil = Op 0x9b

let f64_floor = Op 0x9c

let f64_trunc = Op 0x9d

let f64_sqrt = Op 0x9f

let f64_add = Op 0xa0

let f64_sub = Op 0xa1

let f64_mul = Op 0xa2

let f64_div = Op 0xa3

let f64_copysign = Op 0xa6

let i32_wrap_i64 = Op 0xa7

let i64_extend_i32_s = Op 0xac

let i64_extend_i32_u = Op 0xad

let f32_demote_f64 = Op 0xb6

let f64_convert_i32_s = Op 0xb7

let f64_convert_i64_s = Op 0xb9

let f64_promote_f32 = Op 0xbb

let i64_reinterpret_f64 = Op 0xbd

let f64_reinterpret_i64 = Op 0xbf

let i32_extend8_s = Op 0xc0

let i32_extend16_s = Op 0xc1

let i32_trunc_sat_f64_s = Op_fc 2

let i64_trunc_sat_f64_s = Op_fc 6

type import_desc =
  | Import_func of functype
  | Import_global of valtype * bool

type func =
  { f_name : string
  ; f_type : functype
  ; f_locals : valtype list
  ; f_body : instr list
  }

type reloc =
  | Reloc_data of int
  | Reloc_table of string
  | Reloc_global of string

type t =
  { imports : (string * string * import_desc) String.Hashtbl.t
  ; mutable import_order : string list
  ; funcs : func String.Hashtbl.t
  ; mutable func_order : string list
  ; elems : int String.Hashtbl.t
  ; mutable elem_order : string list
  ; data : Buffer.t
  ; mutable relocs : (int * reloc * int32) list
  ; mutable exports : (string * [ `Func of string | `Global of int ]) list
  ; mutable weak : (string * string) list
  ; mutable primitives : (string * int) list
  }

let create () =
  { imports = String.Hashtbl.create 256
  ; import_order = []
  ; funcs = String.Hashtbl.create 1024
  ; func_order = []
  ; elems = String.Hashtbl.create 256
  ; elem_order = []
  ; data = Buffer.create 65536
  ; relocs = []
  ; exports = []
  ; weak = []
  ; primitives = []
  }

let import m ~module_ ~name desc =
  let key = module_ ^ "." ^ name in
  (match String.Hashtbl.find_opt m.imports key with
  | Some (_, _, d) ->
      if not (Poly.equal d desc)
      then
        failwith (Printf.sprintf "c_of_ocaml: %s imported with two different types" key)
  | None ->
      String.Hashtbl.add m.imports key (module_, name, desc);
      m.import_order <- key :: m.import_order);
  key

let import_func m ?(module_ = "env") name typ = import m ~module_ ~name (Import_func typ)

let import_global m ~module_ name ~mut typ =
  import m ~module_ ~name (Import_global (typ, mut))

let memory_base = "env.__memory_base"

let table_base = "env.__table_base"

let declare_bases m =
  ignore (import_global m ~module_:"env" "__memory_base" ~mut:false I32);
  ignore (import_global m ~module_:"env" "__table_base" ~mut:false I32)

let got_mem m name = import_global m ~module_:"GOT.mem" name ~mut:true I32

let got_func m name = import_global m ~module_:"GOT.func" name ~mut:true I32

(* The C type of a primitive: its arguments, or an array and their number *)
let primitive_type arity =
  { params = (if arity > 5 then [ I32; I32 ] else List.init ~len:arity ~f:(fun _ -> I32))
  ; results = [ I32 ]
  }

let weak m module_ name =
  if not (List.mem ~eq:Poly.equal (module_, name) m.weak)
  then m.weak <- (module_, name) :: m.weak

(* The address of the C primitive [name]: that of ocaml-emcc's adapter when the
   program defines one, for a stub whose C signature differs from its OCaml
   arity. A primitive the program lacks is replaced when the module is loaded
   by a function raising [Failure], as ocaml-emcc does when linking *)
let primitive_address m name ~arity =
  let adapter = "ocaml_emcc_adapt__" ^ name in
  let key = got_func m adapter in
  weak m "GOT.func" adapter;
  weak m "GOT.func" name;
  if not (List.exists m.primitives ~f:(fun (n, _) -> String.equal n name))
  then m.primitives <- (name, arity) :: m.primitives;
  [ Global_get key; Global_get (got_func m name); Global_get key; Select ]

let add_func m f =
  if String.Hashtbl.mem m.funcs f.f_name
  then failwith (Printf.sprintf "c_of_ocaml: function %s defined twice" f.f_name);
  String.Hashtbl.add m.funcs f.f_name f;
  m.func_order <- f.f_name :: m.func_order

let has_func m name = String.Hashtbl.mem m.funcs name

let elem m name =
  match String.Hashtbl.find_opt m.elems name with
  | Some i -> i
  | None ->
      let i = String.Hashtbl.length m.elems in
      String.Hashtbl.add m.elems name i;
      m.elem_order <- name :: m.elem_order;
      i

let align_data m n =
  while Buffer.length m.data mod n <> 0 do
    Buffer.add_char m.data '\000'
  done

let data_offset m = Buffer.length m.data

let add_word m (w : int32) =
  let b = Bytes.create 4 in
  Bytes.set_int32_le b 0 w;
  Buffer.add_bytes m.data b

let add_reloc_word m reloc addend =
  m.relocs <- (data_offset m, reloc, addend) :: m.relocs;
  add_word m 0l

let export m name e = m.exports <- (name, e) :: m.exports

let rec uleb b n =
  let byte = n land 0x7f in
  let n = n lsr 7 in
  if n = 0
  then Buffer.add_char b (Char.chr byte)
  else (
    Buffer.add_char b (Char.chr (byte lor 0x80));
    uleb b n)

let rec sleb64 b (n : int64) =
  let byte = Int64.to_int (Int64.logand n 0x7fL) in
  let n' = Int64.shift_right n 7 in
  if
    (Int64.equal n' 0L && byte land 0x40 = 0)
    || (Int64.equal n' (-1L) && byte land 0x40 <> 0)
  then Buffer.add_char b (Char.chr byte)
  else (
    Buffer.add_char b (Char.chr (byte lor 0x80));
    sleb64 b n')

let sleb32 b n = sleb64 b (Int64.of_int32 n)

let name b s =
  uleb b (String.length s);
  Buffer.add_string b s

let vec b l f =
  uleb b (List.length l);
  List.iter l ~f

let valtype b t =
  Buffer.add_char
    b
    (match t with
    | I32 -> '\x7f'
    | I64 -> '\x7e'
    | F32 -> '\x7d'
    | F64 -> '\x7c')

let blocktype b t =
  match t with
  | None -> Buffer.add_char b '\x40'
  | Some t -> valtype b t

let section b id contents =
  Buffer.add_char b (Char.chr id);
  uleb b (Buffer.length contents);
  Buffer.add_buffer b contents

type ctx =
  { types : int String.Hashtbl.t
  ; mutable type_list : functype list
  ; func_index : int String.Hashtbl.t
  ; global_index : int String.Hashtbl.t
  ; mutable hints : (int * bool) list
  }

let type_key t =
  let c t =
    match t with
    | I32 -> 'i'
    | I64 -> 'l'
    | F32 -> 'f'
    | F64 -> 'd'
  in
  String.init (List.length t.params) ~f:(fun i -> c (List.nth t.params i))
  ^ ":"
  ^ String.init (List.length t.results) ~f:(fun i -> c (List.nth t.results i))

let type_index ctx t =
  let k = type_key t in
  match String.Hashtbl.find_opt ctx.types k with
  | Some i -> i
  | None ->
      let i = String.Hashtbl.length ctx.types in
      String.Hashtbl.add ctx.types k i;
      ctx.type_list <- t :: ctx.type_list;
      i

let func_index ctx f =
  match String.Hashtbl.find_opt ctx.func_index f with
  | Some i -> i
  | None -> failwith (Printf.sprintf "c_of_ocaml: unknown wasm function %s" f)

let global_index ctx g =
  match String.Hashtbl.find_opt ctx.global_index g with
  | Some i -> i
  | None -> failwith (Printf.sprintf "c_of_ocaml: unknown wasm global %s" g)

let memarg b ~align offset =
  uleb b align;
  uleb b offset

let load_op l =
  match l with
  | I32_load -> 0x28, 2
  | I64_load -> 0x29, 3
  | F32_load -> 0x2a, 2
  | F64_load -> 0x2b, 3
  | I32_load8_s -> 0x2c, 0
  | I32_load8_u -> 0x2d, 0
  | I32_load16_s -> 0x2e, 1
  | I32_load16_u -> 0x2f, 1
  | I64_load32_s -> 0x34, 2
  | I64_load32_u -> 0x35, 2

let store_op s =
  match s with
  | I32_store -> 0x36, 2
  | I64_store -> 0x37, 3
  | F32_store -> 0x38, 2
  | F64_store -> 0x39, 3
  | I32_store8 -> 0x3a, 0
  | I32_store16 -> 0x3b, 1

let rec instr ctx b labels i =
  let depth l =
    let rec find d ls =
      match ls with
      | [] -> failwith (Printf.sprintf "c_of_ocaml: label %d out of scope" l)
      | Some l' :: _ when l = l' -> d
      | _ :: r -> find (d + 1) r
    in
    find 0 labels
  in
  let op c = Buffer.add_char b (Char.chr c) in
  match i with
  | Block (l, t, body) ->
      op 0x02;
      blocktype b t;
      instrs ctx b (Some l :: labels) body;
      op 0x0b
  | Loop (l, body) ->
      op 0x03;
      blocktype b None;
      instrs ctx b (Some l :: labels) body;
      op 0x0b
  | If (t, i1, i2) ->
      (match i1 with
      | Hint h :: _ -> ctx.hints <- (Buffer.length b, h) :: ctx.hints
      | _ -> ());
      op 0x04;
      blocktype b t;
      instrs ctx b (None :: labels) i1;
      if not (List.is_empty i2)
      then (
        op 0x05;
        instrs ctx b (None :: labels) i2);
      op 0x0b
  | Br l ->
      op 0x0c;
      uleb b (depth l)
  | Br_if l ->
      op 0x0d;
      uleb b (depth l)
  | Br_table (ls, l) ->
      op 0x0e;
      vec b ls (fun l -> uleb b (depth l));
      uleb b (depth l)
  | Return -> op 0x0f
  | Unreachable -> op 0x00
  | Drop -> op 0x1a
  | Select -> op 0x1b
  | Call f ->
      op 0x10;
      uleb b (func_index ctx f)
  | Return_call f ->
      op 0x12;
      uleb b (func_index ctx f)
  | Call_indirect t ->
      op 0x11;
      uleb b (type_index ctx t);
      uleb b 0
  | Return_call_indirect t ->
      op 0x13;
      uleb b (type_index ctx t);
      uleb b 0
  | Local_get n ->
      op 0x20;
      uleb b n
  | Local_set n ->
      op 0x21;
      uleb b n
  | Local_tee n ->
      op 0x22;
      uleb b n
  | Global_get g ->
      op 0x23;
      uleb b (global_index ctx g)
  | Global_set g ->
      op 0x24;
      uleb b (global_index ctx g)
  | Load (l, offset) ->
      let c, align = load_op l in
      op c;
      memarg b ~align offset
  | Store (s, offset) ->
      let c, align = store_op s in
      op c;
      memarg b ~align offset
  | I32_const n ->
      op 0x41;
      sleb32 b n
  | I64_const n ->
      op 0x42;
      sleb64 b n
  | F64_const bits ->
      op 0x44;
      let by = Bytes.create 8 in
      Bytes.set_int64_le by 0 bits;
      Buffer.add_bytes b by
  | Op c -> op c
  | Op_fc c ->
      op 0xfc;
      uleb b c
  | Hint _ -> ()

and instrs ctx b labels l = List.iter l ~f:(fun i -> instr ctx b labels i)

let custom b name contents =
  let s = Buffer.create (Buffer.length contents + 16) in
  Buffer.add_string
    s
    (let n = Buffer.create 16 in
     uleb n (String.length name);
     Buffer.add_string n name;
     Buffer.contents n);
  Buffer.add_buffer s contents;
  section b 0 s

(* Live ranges in code order, spanning the loops where the local is
   accessed: sound since the other edges go forward *)
let coalesce_locals f =
  let nparams = List.length f.f_type.params in
  let nlocals = List.length f.f_locals in
  let first = Array.make nlocals max_int in
  let last = Array.make nlocals (-1) in
  let read_first = Array.make nlocals false in
  let pos = ref 0 in
  let loops = ref [] in
  let access ~write l =
    if l >= nparams
    then (
      let i = l - nparams in
      if first.(i) = max_int && not write then read_first.(i) <- true;
      first.(i) <- min first.(i) !pos;
      last.(i) <- max last.(i) !pos)
  in
  let rec scan l =
    List.iter l ~f:(fun i ->
        incr pos;
        match i with
        | Block (_, _, b) -> scan b
        | Loop (_, b) ->
            let start = !pos in
            scan b;
            loops := (start, !pos) :: !loops
        | If (_, a, b) ->
            scan a;
            scan b
        | Local_get l -> access ~write:false l
        | Local_set l | Local_tee l -> access ~write:true l
        | _ -> ())
  in
  scan f.f_body;
  for i = 0 to nlocals - 1 do
    if read_first.(i) then first.(i) <- 0
  done;
  let changed = ref true in
  while !changed do
    changed := false;
    List.iter !loops ~f:(fun (s, e) ->
        for i = 0 to nlocals - 1 do
          if
            last.(i) >= 0
            && first.(i) <= e
            && last.(i) >= s
            && (first.(i) > s || last.(i) < e)
          then (
            first.(i) <- min first.(i) s;
            last.(i) <- max last.(i) e;
            changed := true)
        done)
  done;
  let types = Array.of_list f.f_locals in
  let order =
    List.sort
      ~cmp:(fun a b -> compare first.(a) first.(b))
      (List.filter (List.init ~len:nlocals ~f:Fun.id) ~f:(fun i -> last.(i) >= 0))
  in
  let slots = ref [] in
  let mapping = Array.make nlocals 0 in
  List.iter order ~f:(fun i ->
      match
        List.find_opt !slots ~f:(fun (_, t, free_from) ->
            Poly.equal t types.(i) && !free_from < first.(i))
      with
      | Some (n, _, free_from) ->
          free_from := last.(i);
          mapping.(i) <- n
      | None ->
          let n = List.length !slots in
          slots := !slots @ [ n, types.(i), ref last.(i) ];
          mapping.(i) <- n);
  let rename l = if l < nparams then l else nparams + mapping.(l - nparams) in
  let rec rewrite l =
    List.map l ~f:(fun i ->
        match i with
        | Block (lab, t, b) -> Block (lab, t, rewrite b)
        | Loop (lab, b) -> Loop (lab, rewrite b)
        | If (t, a, b) -> If (t, rewrite a, rewrite b)
        | Local_get l -> Local_get (rename l)
        | Local_set l -> Local_set (rename l)
        | Local_tee l -> Local_tee (rename l)
        | i -> i)
  in
  { f with f_locals = List.map !slots ~f:(fun (_, t, _) -> t); f_body = rewrite f.f_body }

let encode m =
  let ctx =
    { types = String.Hashtbl.create 64
    ; type_list = []
    ; func_index = String.Hashtbl.create 1024
    ; global_index = String.Hashtbl.create 64
    ; hints = []
    }
  in
  let imports =
    List.rev_map m.import_order ~f:(fun key -> key, String.Hashtbl.find m.imports key)
  in
  let nfuncs = ref 0 in
  let nglobals = ref 0 in
  List.iter imports ~f:(fun (key, (_, _, desc)) ->
      match desc with
      | Import_func t ->
          ignore (type_index ctx t);
          String.Hashtbl.add ctx.func_index key !nfuncs;
          incr nfuncs
      | Import_global _ ->
          String.Hashtbl.add ctx.global_index key !nglobals;
          incr nglobals);
  let funcs =
    List.rev_map m.func_order ~f:(fun n ->
        coalesce_locals (String.Hashtbl.find m.funcs n))
  in
  List.iter funcs ~f:(fun f ->
      ignore (type_index ctx f.f_type);
      String.Hashtbl.add ctx.func_index f.f_name !nfuncs;
      incr nfuncs);
  let defined_globals =
    List.filter_map m.exports ~f:(fun (n, e) ->
        match e with
        | `Global off -> Some (n, off)
        | `Func _ -> None)
  in
  List.iter defined_globals ~f:(fun (n, _) ->
      String.Hashtbl.add ctx.global_index ("export." ^ n) !nglobals;
      incr nglobals);
  let code = Buffer.create 65536 in
  let hints = ref [] in
  vec code funcs (fun f ->
      let body = Buffer.create 4096 in
      let rec groups l =
        match l with
        | [] -> []
        | t :: r -> (
            match groups r with
            | (n, t') :: g when Poly.equal t t' -> (n + 1, t) :: g
            | g -> (1, t) :: g)
      in
      vec body (groups f.f_locals) (fun (n, t) ->
          uleb body n;
          valtype body t);
      ctx.hints <- [];
      (try instrs ctx body [] f.f_body
       with Failure msg -> failwith (Printf.sprintf "%s (in %s)" msg f.f_name));
      if not (List.is_empty ctx.hints)
      then hints := (func_index ctx f.f_name, List.rev ctx.hints) :: !hints;
      Buffer.add_char body '\x0b';
      uleb code (Buffer.length body);
      Buffer.add_buffer code body);
  let b = Buffer.create (Buffer.length code + Buffer.length m.data + 65536) in
  Buffer.add_string b "\000asm\001\000\000\000";
  let table_size = String.Hashtbl.length m.elems in
  (let s = Buffer.create 32 in
   let mem_info = Buffer.create 16 in
   uleb mem_info (Buffer.length m.data);
   uleb mem_info 3;
   uleb mem_info table_size;
   uleb mem_info 0;
   Buffer.add_char s '\001';
   uleb s (Buffer.length mem_info);
   Buffer.add_buffer s mem_info;
   if not (List.is_empty m.weak)
   then (
     let info = Buffer.create 256 in
     vec info m.weak (fun (module_, sym) ->
         name info module_;
         name info sym;
         uleb info 1);
     Buffer.add_char s '\004';
     uleb s (Buffer.length info);
     Buffer.add_buffer s info);
   let arch = Buffer.create 8 in
   name arch "wasm32";
   Buffer.add_char s '\006';
   uleb s (Buffer.length arch);
   Buffer.add_buffer s arch;
   custom b "dylink.0" s);
  (let s = Buffer.create 1024 in
   let types = List.rev ctx.type_list in
   vec s types (fun t ->
       Buffer.add_char s '\x60';
       vec s t.params (valtype s);
       vec s t.results (valtype s));
   section b 1 s);
  (let s = Buffer.create 4096 in
   let all =
     [ "env.memory", ("env", "memory", `Memory)
     ; "env.__indirect_function_table", ("env", "__indirect_function_table", `Table)
     ]
     @ List.map imports ~f:(fun (key, (mo, n, d)) -> key, (mo, n, `Desc d))
   in
   vec s all (fun (_, (mo, n, d)) ->
       name s mo;
       name s n;
       match d with
       | `Memory ->
           Buffer.add_char s '\x02';
           Buffer.add_char s '\x00';
           uleb s 1
       | `Table ->
           Buffer.add_char s '\x01';
           Buffer.add_char s '\x70';
           Buffer.add_char s '\x00';
           uleb s table_size
       | `Desc (Import_func t) ->
           Buffer.add_char s '\x00';
           uleb s (type_index ctx t)
       | `Desc (Import_global (t, mut)) ->
           Buffer.add_char s '\x03';
           valtype s t;
           Buffer.add_char s (if mut then '\x01' else '\x00'));
   section b 2 s);
  (let s = Buffer.create 1024 in
   vec s funcs (fun f -> uleb s (type_index ctx f.f_type));
   section b 3 s);
  (let s = Buffer.create 64 in
   vec s defined_globals (fun (_, off) ->
       valtype s I32;
       Buffer.add_char s '\x00';
       Buffer.add_char s '\x41';
       sleb32 s (Int32.of_int off);
       Buffer.add_char s '\x0b');
   section b 6 s);
  (let s = Buffer.create 256 in
   vec s (List.rev m.exports) (fun (n, e) ->
       name s n;
       match e with
       | `Func f ->
           Buffer.add_char s '\x00';
           uleb s (func_index ctx f)
       | `Global _ ->
           Buffer.add_char s '\x03';
           uleb s (global_index ctx ("export." ^ n)));
   section b 7 s);
  if table_size > 0
  then (
    let s = Buffer.create 1024 in
    uleb s 1;
    Buffer.add_char s '\x00';
    Buffer.add_char s '\x23';
    uleb s (global_index ctx table_base);
    Buffer.add_char s '\x0b';
    vec s (List.rev m.elem_order) (fun f -> uleb s (func_index ctx f));
    section b 9 s);
  if not (List.is_empty !hints)
  then (
    let s = Buffer.create 4096 in
    vec s (List.rev !hints) (fun (i, hs) ->
        uleb s i;
        vec s hs (fun (offset, h) ->
            uleb s offset;
            uleb s 1;
            Buffer.add_char s (if h then '\001' else '\000')));
    custom b "metadata.code.branch_hint" s);
  section b 10 code;
  (let s = Buffer.create (Buffer.length m.data + 16) in
   uleb s 1;
   Buffer.add_char s '\x00';
   Buffer.add_char s '\x23';
   uleb s (global_index ctx memory_base);
   Buffer.add_char s '\x0b';
   uleb s (Buffer.length m.data);
   Buffer.add_buffer s m.data;
   section b 11 s);
  (let s = Buffer.create 4096 in
   let names = Buffer.create 4096 in
   let named =
     List.filter_map imports ~f:(fun (key, (_, _, d)) ->
         match d with
         | Import_func _ -> Some key
         | Import_global _ -> None)
     @ List.map funcs ~f:(fun f -> f.f_name)
   in
   vec names named (fun n ->
       uleb names (func_index ctx n);
       name names n);
   Buffer.add_char s '\001';
   uleb s (Buffer.length names);
   Buffer.add_buffer s names;
   custom b "name" s);
  (let s = Buffer.create 1024 in
   List.iter
     (List.sort ~cmp:(fun (a, _) (b, _) -> String.compare a b) m.primitives)
     ~f:(fun (name, arity) -> Printf.bprintf s "%s %d\n" name arity);
   custom b "lwasm.primitives" s);
  Buffer.contents b
