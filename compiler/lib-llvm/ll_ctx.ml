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


(* The context of the translation: what is known of the program, and the
   context of the function being translated *)

open! Stdlib
open Code
open! Ll_ir

type prog =
  { out : Ll_data.output
  ; funs : Buffer.t  (** The definitions of the functions *)
  ; types : Typing.t
  ; facts : C_facts.facts
  ; global_flow_info : Global_flow.info
  ; closures : Closure_conversion.closure Var.Map.t
  ; blocks : Code.block Addr.Map.t
  ; allocated : BitSet.t  (** The variables bound to a block or a closure allocated *)
  ; tested : BitSet.t
        (** The blocks testing a parameter which some edges give a block or a
            closure allocated *)
  ; globals : string Var.Hashtbl.t  (** The toplevel values in globals *)
  ; statics : string Var.Hashtbl.t
        (** The constants and closed closures: an LLVM constant of type [vt] *)
  ; fun_names : string Var.Hashtbl.t
  ; fun_params : repr list Var.Hashtbl.t
  ; fun_ret : repr Var.Hashtbl.t
  ; mutable raising : Var.Set.t  (** The functions which may raise *)
  ; summaries : (bool * Var.Set.t) Var.Hashtbl.t
        (** Whether each function raises by itself, and its known callees outside
            any handler *)
  ; mutable apply_arities : IntSet.t  (** The [camll_applyN] used *)
  ; mutable max_arity : int
  ; primitives : int String.Hashtbl.t  (** The C primitives called, and their arity *)
  ; debug_info : bool  (** Record backtraces *)
  ; polling : bool
        (** The program uses threads, domains or Gc.Memprof: the loops and the
            functions making tail calls poll *)
  }

type location =
  | Local
  | Env of int  (** A field of the closure *)
  | Sibling of int  (** A function of the same closure, at this offset in words *)
  | Global of string
  | Static of string

type trap =
  { exn_var : Var.t
  ; handler : string  (** The LLVM block of the handler *)
  }

(* A phi node: its result, type and incoming values *)
type phi =
  { result : string
  ; ty : string
  ; mutable incoming : (string * string) list
  }

type fctx =
  { p : prog
  ; b : builder
  ; fn : Var.t option  (** [None] for the toplevel code *)
  ; tailcc : bool  (** The function has the calling convention of OCaml functions *)
  ; env_var : Var.t
  ; locations : location Var.Hashtbl.t
  ; values : string Var.Hashtbl.t  (** The LLVM value of each local variable *)
  ; assigned : string Var.Hashtbl.t  (** The variables in allocas *)
  ; ret : repr
  ; traps : trap list Addr.Hashtbl.t  (** The handlers in scope in each block *)
  ; handlers : string Addr.Hashtbl.t  (** Of the blocks ending with a Pushtrap *)
  ; loop_headers : unit Addr.Hashtbl.t
  ; phis : phi list String.Hashtbl.t  (** By LLVM block *)
  ; mutable position : Parse_info.t option
  ; mutable call_position : Parse_info.t option
        (** The event after the instruction translated, for the backtraces
            (the location of a call is the event after it) *)
  ; mutable raises_self : bool
        (** The function may return an exception result by itself *)
  ; mutable callees : Var.Set.t
        (** The known functions called outside any handler: it raises if they do *)
  }

let block_label pc = Printf.sprintf "L%d" pc

(* Static data first: a constant may also be held by a global *)
let location ctx x =
  match Var.Hashtbl.find_opt ctx.p.statics x with
  | Some e -> Some (Static e)
  | None -> (
      match Var.Hashtbl.find_opt ctx.locations x with
      | Some _ as l -> l
      | None -> (
          match Var.Hashtbl.find_opt ctx.p.globals x with
          | Some g -> Some (Global g)
          | None -> None))

let type_repr (t : Typing.typ) =
  match t with
  | Number (Float, Unboxed) -> Some Dbl
  | Number (Int64, Unboxed) -> Some I64
  | Number (Int32, Unboxed) -> Some I32
  | Number (Nativeint, Unboxed) -> Some Nat
  | _ -> None

(* The representation of a local variable *)
let local_repr p x =
  match type_repr (Typing.var_type p.types x) with
  | Some r -> r
  | None -> if BitSet.mem p.facts.C_facts.is_int (Var.idx x) then Tag else Val

let var_repr ctx x =
  if Var.equal x ctx.env_var
  then Val
  else
    match location ctx x with
    | Some Local -> local_repr ctx.p x
    | Some (Env _ | Sibling _ | Global _ | Static _) | None -> Val

(* A phi node of the LLVM block [l] *)
let phi ctx l ~result ~ty =
  let l' = String.Hashtbl.find_opt ctx.phis l |> Option.value ~default:[] in
  match List.find_opt l' ~f:(fun ph -> String.equal ph.result result) with
  | Some ph -> ph
  | None ->
      let ph = { result; ty; incoming = [] } in
      String.Hashtbl.replace ctx.phis l (ph :: l');
      ph

let add_incoming ph v pred = ph.incoming <- (v, pred) :: ph.incoming
