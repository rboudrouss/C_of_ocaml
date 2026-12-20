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

(* Ramsey, "Beyond Relooper: Recursive Translation of Unstructured Control
   Flow to Structured Control Flow", ICFP 2022 *)

open! Stdlib
open Lw_wasm

let block_label n = 2 * n

let loop_label n = (2 * n) + 1

let f ~entry ~succs ~merge ~emit =
  let rpo = Int.Hashtbl.create 64 in
  let order = ref [] in
  let visited = Int.Hashtbl.create 64 in
  let rec dfs n =
    Int.Hashtbl.add visited n ();
    List.iter (succs n) ~f:(fun m -> if not (Int.Hashtbl.mem visited m) then dfs m);
    order := n :: !order
  in
  dfs entry;
  let order = Array.of_list !order in
  Array.iteri order ~f:(fun i n -> Int.Hashtbl.add rpo n i);
  let index n = Int.Hashtbl.find rpo n in
  let preds = Int.Hashtbl.create 64 in
  Array.iter order ~f:(fun n ->
      List.iter (succs n) ~f:(fun m -> Int.Hashtbl.add preds m n));
  let idom = Array.make (Array.length order) (-1) in
  idom.(0) <- 0;
  let rec intersect a b =
    if a = b
    then a
    else if a > b
    then intersect idom.(a) b
    else intersect a idom.(b)
  in
  let changed = ref true in
  while !changed do
    changed := false;
    for i = 1 to Array.length order - 1 do
      let ps =
        List.filter_map (Int.Hashtbl.find_all preds order.(i)) ~f:(fun p ->
            let j = index p in
            if idom.(j) >= 0 then Some j else None)
      in
      match ps with
      | [] -> ()
      | p :: r ->
          let d = List.fold_left r ~init:p ~f:intersect in
          if idom.(i) <> d
          then (
            idom.(i) <- d;
            changed := true)
    done
  done;
  let rec dominates a b = a = b || (b <> 0 && dominates a idom.(b)) in
  let loop_header = Array.make (Array.length order) false in
  let forward_preds = Array.make (Array.length order) 0 in
  Array.iteri order ~f:(fun i n ->
      List.iter (succs n) ~f:(fun m ->
          let j = index m in
          if j <= i
          then (
            if not (dominates j i)
            then failwith "c_of_ocaml: irreducible control flow";
            loop_header.(j) <- true)
          else forward_preds.(j) <- forward_preds.(j) + 1));
  let is_merge j = forward_preds.(j) > 1 || merge order.(j) in
  let children = Array.make (Array.length order) [] in
  for i = Array.length order - 1 downto 1 do
    children.(idom.(i)) <- i :: children.(idom.(i))
  done;
  let rec do_tree i =
    let merges =
      List.sort ~cmp:(fun a b -> compare b a) (List.filter children.(i) ~f:is_merge)
    in
    let body = node_within i merges in
    if loop_header.(i) then [ Loop (loop_label order.(i), body) ] else body
  and node_within i merges =
    match merges with
    | [] -> emit order.(i) (fun m -> branch i m)
    | j :: r -> Block (block_label order.(j), None, node_within i r) :: do_tree j
  and branch i m =
    let j = index m in
    if j <= i
    then [ Br (loop_label m) ]
    else if is_merge j
    then [ Br (block_label m) ]
    else (
      assert (idom.(j) = i);
      do_tree j)
  in
  do_tree 0
