# The LLVM backend of llvm_of_ocaml

> Experimental, mostly vibe-coded and not actively maintained: it lives on
> the `exp-llvm` branch only (see the top-level [README](../../README.md)).

`llvm_of_ocaml program.bc -o program` compiles an OCaml bytecode executable
to native code through LLVM. The bytecode goes through the optimizations of
js_of_ocaml (`compiler/lib`, target `C`), the passes and analyses of the C
backend (`compiler/lib-c`: closure conversion, globals, typing of unboxed
numbers), then this library translates it into LLVM IR. The executable is
linked with the bytecode runtime of OCaml (`libcamlrun.a`) without its
interpreter, and with `runtime/llvm/camll_runtime.c`, which replaces the
parts of the runtime tied to the interpreter (`interp.c`, `callback.c`,
`backtrace_byt.c`, `meta.c`, `dynlink.c`) and to its stacks (`fiber.c`).
The C stubs of the libraries are the static libraries of their bytecode
stubs (`dllNAME.so` in the executable: `libNAME.a`).

## Usage

```sh
ocamlfind ocamlc -package unix -linkpkg prog.ml -o prog.bc   # or dune, (modes byte)
llvm_of_ocaml prog.bc -o prog
```

`opt`, `llc`, `llvm-split`, `objcopy`, `clang` and the `ocamlc` of the switch
which compiled the bytecode must be in `PATH` (LLVM 19 or later). The stubs
of the libraries are found from the bytecode; their system libraries are
given with `-cclib` (`-cclib -lgmp` for zarith). `--opt 3` optimizes the
intermediate code more, `-O N` sets the level of LLVM, `-j N` the parallel
jobs of the code generation. Tests: `tools/llvm_of_ocaml_tests.sh`.

## Targets

On x86-64 and i686, the runtime finds the frames of the generated code from
the layout of its frames, and switches fibers in assembly code. Elsewhere,
or with `--portable`, it finds them with the unwind tables
(`_Unwind_Backtrace`, the layout of each frame learned once from them),
switches fibers with `camll_swap` (x86-64, i686, AArch64) or `swapcontext`,
and the generated code reaches the thread-local variables through functions
which do not keep their addresses across calls (a fiber may be resumed by
another thread).

`--target TRIPLE --sysroot DIR --target-lib DIR` compiles for another
target, with the runtime of OCaml compiled for it (`caml/`, `libcamlrun.a`,
the stub libraries, `Makefile.config`: `./configure --host=TRIPLE
CC="clang --target=TRIPLE --sysroot=DIR" --disable-native-compiler`, then
`make runtime/libcamlrun.a`). The tests run on another target with `RUN`
(an emulator) and `TARGET_LIB` (see `tools/llvm_of_ocaml_tests.sh`).

LLVM supports the statepoints and the guaranteed tail calls the generated
code needs on x86-64, i686, AArch64 and LoongArch64 (not on ARM, RISC-V,
PowerPC, MIPS, SystemZ, WebAssembly as of LLVM 23). Tested: x86-64, AArch64
(qemu), i686.

On 32-bit targets (a data layout with 32-bit pointers), the integers of the
size of a word are written `iW` in the generated code, replaced at the end;
the stack maps go through assembly code (their 64-bit addresses of
functions have no relocation in 32-bit ELF, and LLVM writes the calls of the
statepoints as 64-bit calls on i686); with `tailcc`, only one argument and
the closure go in registers on i686, the others through `camll_args` (the
arguments of `camll_perform`, `camll_reperform`, `camll_resume` too). The
stacks of the fibers have 256 KiB (`CAMLL_FIBER_STACK`, in KiB).

## Modules

- `ll_ir.ml`: the text of LLVM IR, the representations of the values, a
  builder of function bodies, the calling convention.
- `ll_data.ml`: static data (constants, closed closures, locations of
  backtraces) and declarations.
- `ll_ctx.ml`: what is known of the program, the context of a function.
- `ll_value.ml`: variables, conversions between representations,
  allocations, exceptions, edges between blocks.
- `ll_prim.ml`: the primitives.
- `ll_func.ml`: closures, applications, effect handlers, instructions,
  functions.
- `ll_apply.ml`: the application functions (`camll_applyN`, partial
  applications, `camll_call_exact`), the prelude of the IR.
- `ll_generate.ml`: the entry point: static data, typing, the functions
  translated twice (to find those which cannot raise), the tables of the
  runtime.

## Conventions

- **Values** are pointers of address space 1 (`ptr addrspace(1)`), which the
  data layout declares non-integral, so that LLVM never turns them into
  integers. Variables known to hold integers are `i64` (tagged), numbers
  that the typing unboxes are `double`, `i64` or `i32`.

- **Garbage collection**: functions have the GC strategy
  `statepoint-example`. After the optimizations, `rewrite-statepoints-for-gc`
  makes each call which may trigger a GC a statepoint: the values live
  across it are spilled to the frame, and recorded in the stack maps
  (`.llvm_stackmaps`), with their relocated versions read back after it.
  Before each call of C code which may trigger a GC (or call OCaml code, or
  switch fibers), the code stores its stack pointer in the running fiber
  (`last_sp`). The runtime finds the frames of the generated code from
  there: the return address below the stack pointer of a frame gives its
  stack map record (size of the frame, offsets of the values), and the
  stack pointer of its caller is past its frame and return address. This
  needs every frame to have its size: arguments are never passed on the
  stack (see below), and stacks are never realigned (`no-realign-stack`).
  A call from C into generated code starts a new segment of frames, linked
  to the previous one.

- **Calling convention**: OCaml functions are `tailcc` (guaranteed tail
  calls, `musttail`), with their arguments then their closure. Beyond 5
  arguments, the others go through a thread-local array (`camll_args`)
  read by the callee on entry, so that no argument is on the stack. The
  GC does not scan this array: its accesses are volatile, so that LLVM
  never moves them across an allocation or a call. Tail
  calls cannot be statepoints: once the inlining is done, the driver marks
  those left `gc-leaf-function`.

- **Exceptions** are returned: a function raising `exn` returns
  `exn + 2` (an exception result, `Is_exception_result`), and each call site
  of a function which may raise checks the result. The functions which
  cannot raise are found by a first translation of the program; they may
  then return unboxed numbers. C primitives which may raise are called
  through wrappers (`camll_ccallN`) turning their `longjmp` into an
  exception result.

- **Backtraces** are those of the bytecode: the locations (enclosing
  definition, range) are those of the debug events of the bytecode, the
  code of a function inlined by js_of_ocaml keeps the location of its call
  (`Parse_bytecode.Debug.inlined_at`), and a tail call leaves no frame. An
  exception records the location of the raise, then of each call it goes
  through. Each call which may trigger a GC has its location in its record
  of the stack maps (a `"deopt"` operand bundle, to which LLVM adds the
  locations of the calls it inlines), from which the runtime builds
  `Printexc.get_callstack`.

- **Allocations** are calls of an allocation function (`allockind`) during
  the optimizations, which LLVM may remove, then inline code bumping the
  minor heap pointer (`camll_alloc`), whose slow path calls the runtime.

- **Closures** have the layout of native code (code pointer, closure info,
  code pointer again for an arity of 2 or more), as the marshaler of the
  runtime expects. Unknown calls go through `camll_applyN`, which checks the
  arity, and makes partial applications or over-applications.

- **Effect handlers**: each fiber has a native stack of its own.
  `camll_perform`, `camll_reperform` and `camll_resume` (tail calls in tail
  position) save the callee-saved registers and the stack pointer, restore
  those of the other fiber, and jump to the closure to call there (a
  handler, or the function resuming the continuation), as if it was called
  where that fiber was left, as `ocamlopt` does: calls and returns stay
  paired, as the processor predicts them.

- **Stacks**: the program runs on a stack of the size of the stacks of
  OCaml 5 (`OCAMLRUNPARAM=l`). Blocks which make calls compare the stack
  pointer with a limit first, and raise `Stack_overflow` below.

## The driver

`compiler/bin-llvm_of_ocaml/llvm_of_ocaml.ml`: `opt -passes=default<O3>`
(without the vectorization of straight-line code), the marking of the tail
calls and of the allocations left, `opt` (inlining of the allocations,
statepoints, then vectorization), `llc -relocation-model=static`, and a link
with `clang -no-pie`. `--keep DIR` keeps the intermediate files;
`LLVM_OF_OCAML_VERBOSE=1` prints the commands.
