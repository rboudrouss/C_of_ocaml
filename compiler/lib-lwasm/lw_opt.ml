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

(* Simplifications of the code of a function, which V8 does not make: its
   baseline compiler translates each instruction as it is, and its optimizing
   compiler reloads imported globals and keeps booleans *)

open! Stdlib
open Lw_wasm

let rec map_lists f l =
  f
    (List.map l ~f:(fun i ->
         match i with
         | Block (lab, t, b) -> Block (lab, t, map_lists f b)
         | Loop (lab, b) -> Loop (lab, map_lists f b)
         | If (t, a, b) -> If (t, map_lists f a, map_lists f b)
         | _ -> i))

let rec iter f l =
  List.iter l ~f:(fun i ->
      f i;
      match i with
      | Block (_, _, b) | Loop (_, b) -> iter f b
      | If (_, a, b) ->
          iter f a;
          iter f b
      | _ -> ())

let caml_state = "GOT.mem.caml_state"

(* The imported globals (the bases of the module, its GOT entries), and the
   pointer to the domain state, constant once the module is loaded, are read
   once at the start of the function when used several times *)
let cache_globals ~fresh body =
  let uses = String.Hashtbl.create 8 in
  let use k =
    String.Hashtbl.replace
      uses
      k
      (1 + Option.value ~default:0 (String.Hashtbl.find_opt uses k))
  in
  let rec count l =
    match l with
    | [] -> ()
    | Global_get k :: Load (I32_load, 0) :: rest when String.equal k caml_state ->
        use "*caml_state";
        count rest
    | Global_get k :: rest ->
        use k;
        count rest
    | (Block (_, _, b) | Loop (_, b)) :: rest ->
        count b;
        count rest
    | If (_, a, b) :: rest ->
        count a;
        count b;
        count rest
    | _ :: rest -> count rest
  in
  count body;
  let shared k = Option.value ~default:0 (String.Hashtbl.find_opt uses k) > 1 in
  let locals = String.Hashtbl.create 8 in
  let order = ref [] in
  let local key load =
    match String.Hashtbl.find_opt locals key with
    | Some l -> l
    | None ->
        let l = fresh () in
        String.Hashtbl.add locals key l;
        order := (l, load) :: !order;
        l
  in
  let rec rewrite acc l =
    match l with
    | [] -> List.rev acc
    | Global_get k :: Load (I32_load, 0) :: rest
      when String.equal k caml_state && shared "*caml_state" ->
        let l = local "*caml_state" [ Global_get k; Load (I32_load, 0) ] in
        rewrite (Local_get l :: acc) rest
    | Global_get k :: rest when shared k ->
        rewrite (Local_get (local k [ Global_get k ]) :: acc) rest
    | i :: rest -> rewrite (i :: acc) rest
  in
  let body = map_lists (rewrite []) body in
  List.concat_map (List.rev !order) ~f:(fun (l, load) -> load @ [ Local_set l ]) @ body

let is_test op = op >= 0x45 && op <= 0x66

let rec boolean acc =
  match acc with
  | Op op :: _ when is_test op -> true
  | Op 0x71 :: I32_const 1l :: _ -> true
  | Op 0x71 :: a when boolean a -> true
  | _ -> false

let fold op a b =
  let s = Int32.to_int (Int32.logand b 31l) in
  match op with
  | 0x6a -> Some (Int32.add a b)
  | 0x6b -> Some (Int32.sub a b)
  | 0x6c -> Some (Int32.mul a b)
  | 0x71 -> Some (Int32.logand a b)
  | 0x72 -> Some (Int32.logor a b)
  | 0x73 -> Some (Int32.logxor a b)
  | 0x74 -> Some (Int32.shift_left a s)
  | 0x75 -> Some (Int32.shift_right a s)
  | 0x76 -> Some (Int32.shift_right_logical a s)
  | _ -> None

let swapped_if t a b =
  match a with
  | Hint h :: a -> If (t, Hint (not h) :: b, a)
  | _ -> If (t, b, a)

let peephole body =
  let gets = Int.Hashtbl.create 64 in
  iter
    (function
      | Local_get l | Local_tee l ->
          Int.Hashtbl.replace
            gets
            l
            (1 + Option.value ~default:0 (Int.Hashtbl.find_opt gets l))
      | _ -> ())
    body;
  let single l = Option.value ~default:0 (Int.Hashtbl.find_opt gets l) = 1 in
  (* [acc] is the code so far, reversed: each rule looks at its end *)
  let rec push acc i =
    match i, acc with
    | Op op, I32_const b :: I32_const a :: acc -> (
        match fold op a b with
        | Some c -> push acc (I32_const c)
        | None -> i :: I32_const b :: I32_const a :: acc)
    | ( Op ((0x6a | 0x6b) as op)
      , I32_const b :: Op ((0x6a | 0x6b) as op') :: I32_const a :: acc ) ->
        let a = if op' = 0x6a then a else Int32.neg a in
        let c = if op = 0x6a then Int32.add a b else Int32.sub a b in
        if Int32.equal c 0l then acc else push (I32_const c :: acc) (Op 0x6a)
    | Op 0x6a, (Local_get _ as x) :: I32_const a :: acc ->
        push (I32_const a :: x :: acc) (Op 0x6a)
    | ( If (t, a, b)
      , Op 0x47
        :: I32_const 1l
        :: Op 0x72
        :: I32_const 1l
        :: Op 0x74
        :: I32_const 1l
        :: acc )
      when boolean acc -> If (t, a, b) :: acc
    | ( If (t, a, b)
      , Op 0x46
        :: I32_const 1l
        :: Op 0x72
        :: I32_const 1l
        :: Op 0x74
        :: I32_const 1l
        :: acc )
      when boolean acc -> swapped_if t a b :: acc
    | Load (k, o), Op 0x6a :: I32_const c :: acc
      when Int32.compare c 0l >= 0 && o >= 0 && Int32.to_int c < 0x40000000 - o ->
        push acc (Load (k, o + Int32.to_int c))
    | ( Store (k, o)
      , ((Local_get _ | I32_const _ | F64_const _ | I64_const _) as v)
        :: Op 0x6a
        :: I32_const c
        :: acc )
      when Int32.compare c 0l >= 0 && o >= 0 && Int32.to_int c < 0x40000000 - o ->
        Store (k, o + Int32.to_int c) :: v :: acc
    | ( If (t, a, b)
      , Op 0x47
        :: I32_const 1l
        :: Local_get x
        :: Local_set y
        :: Op 0x72
        :: I32_const 1l
        :: Op 0x74
        :: I32_const 1l
        :: Op test
        :: acc )
      when x = y && single x && is_test test -> If (t, a, b) :: Op test :: acc
    | ( If (t, a, b)
      , Op 0x46
        :: I32_const 1l
        :: Local_get x
        :: Local_set y
        :: Op 0x72
        :: I32_const 1l
        :: Op 0x74
        :: I32_const 1l
        :: Op test
        :: acc )
      when x = y && single x && is_test test -> swapped_if t a b :: Op test :: acc
    | Local_get x, Local_set y :: acc when x = y ->
        if single x then acc else Local_tee x :: acc
    | _ -> i :: acc
  in
  map_lists (fun l -> List.rev (List.fold_left l ~init:[] ~f:push)) body
