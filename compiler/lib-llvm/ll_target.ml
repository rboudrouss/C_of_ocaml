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

(* The target of the generated code *)

(* No assumption on the architecture: the runtime finds the frames with the
   unwind tables, and switches fibers with [ucontext] *)
let portable = ref false

(* The C primitives raise by unwinding the stack to the wrappers calling
   them, instead of a [longjmp] to a context saved by each call *)
let unwind = ref false

(* The data layout of the target, without the non-integral address space of
   the values *)
let datalayout =
  ref "e-m:e-p270:32:32-p271:32:32-p272:64:64-i64:64-i128:128-f80:128-n8:16:32:64-S128"

(* The target triple, when not the host *)
let triple : string option ref = ref None

(* How the generated code reaches the thread-local variables of the
   runtime. A fiber may be resumed by another thread: their addresses
   cannot be kept across calls, which LLVM does when it reads the thread
   pointer from a system register (AArch64) or calls a function (other
   targets, Mach-O). *)
type tls =
  | Direct  (** Through a segment register (x86) *)
  | Aarch64_thread_pointer
      (** [TPIDR_EL0], read each time, plus an offset computed by the runtime *)
  | Call  (** A function of the runtime *)

let tls = ref Direct

let tls_variables =
  [ "caml_state"
  ; "camll_running"
  ; "camll_stack_limit"
  ; "camll_args"
  ; "camll_msg"
  ; "camll_msg_n"
  ]

(* The size of a word (of a value) in bytes; the generated code names the
   integers of this size [iW] (see [Ll_generate]) *)
let word_size = ref 8

(* The arguments of the OCaml functions passed in registers, the closure
   being the last one; the others go through [camll_args] (with [tailcc],
   2 registers on i686) *)
let register_args = ref 5

(* The default location of the standard library of the program
   ([%standard_library_default], OCaml 5.5), and its value given to the
   linker (-set-runtime-default) *)
let stdlib_default = ref ""

let stdlib_override : string option ref = ref None

type native_repr =
  | Value
  | Float
  | Int64
  | Int32
  | Nativeint
  | Untagged

(* The primitives declared [@@noalloc]: their C function in native code, and
   the representations of its arguments and result *)
let noalloc_primitives : (string * native_repr list * native_repr) Stdlib.StringMap.t ref
    =
  ref Stdlib.StringMap.empty
