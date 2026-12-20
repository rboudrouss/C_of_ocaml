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

module Integer : sig
  type kind =
    | Ref
    | Normalized
    | Unnormalized
end

type boxed_number =
  | Int32
  | Int64
  | Nativeint
  | Float
  | Float32

type boxed_status =
  | Boxed
  | Unboxed

type typ =
  | Top
  | Int of Integer.kind
  | Number of boxed_number * boxed_status
  | Tuple of typ array
  | Bigarray of Optimization_hint.Bigarray.t
  | Null
  | Bot

val constant_type : Code.constant -> typ

val can_unbox_parameters : Call_graph_analysis.t -> Code.Var.t -> bool

val bigarray_element_type : Optimization_hint.Bigarray.kind -> typ

val specialized_bigarray : typ -> Optimization_hint.Bigarray.t option
(** The bigarrays whose elements the C code accesses directly, with
    unboxed numbers *)

type t

val var_type : t -> Code.Var.t -> typ

val return_type : t -> Code.Var.t -> typ

val reset : unit -> unit

val register_prim : string -> unbox:bool -> typ -> unit

val prepare : global_flow_state:Global_flow.state -> Code.program -> unit
(** To call once before [f] *)

val f :
     ?box_at_branches:bool
  -> global_flow_state:Global_flow.state
  -> global_flow_info:Global_flow.info
  -> fun_info:Call_graph_analysis.t
  -> unboxed_returns:(Code.Var.t -> bool)
  -> deadcode_sentinel:Code.Var.t
  -> boxed:Code.Var.t list
  -> Code.program
  -> t
(** [boxed]: variables which must be boxed. [unboxed_returns]: the
    functions which may return unboxed numbers (those which cannot raise),
    if they are only called directly. [box_at_branches]: the code generator
    boxes the numbers given to block parameters holding values at the
    branches (default [false]). *)
