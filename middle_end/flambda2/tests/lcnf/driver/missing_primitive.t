Without -lean-stub-missing-externs, a call to a function of Lean's runtime
that the OxCaml runtime lacks is an error in a module of the user. The
error names the declaration that calls the function, and the function. In
a module of Lean's libraries the call compiles, and nothing is printed. A
program that imports the module links, and fails only if it runs the
call. The library module of the check is one that the user did not
compile: Lean finds it in the Lean directory. The argument of the call in
the module of the user is not a constant, as it is in stubbed_extern.t.

  $ cat > Missingprimitive.lean <<END
  > @[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
  > def main (args : List String) : IO Unit :=
  >   IO.println (noSuchFunction args.length)
  > END
  $ ocamlopt_lean -O3 -I _lean -c Missingprimitive.lean > compile.log 2>&1
  [2]
  $ grep -o -F "in main (Missingprimitive.lean:2): noSuchFunction is the \
  > primitive lean_no_such_function, which the OxCaml Lean runtime does not \
  > implement" compile.log
  in main (Missingprimitive.lean:2): noSuchFunction is the primitive lean_no_such_function, which the OxCaml Lean runtime does not implement
  $ cat > Missinglibrary.lean <<END
  > @[extern "lean_no_such_function"] opaque noSuchFunction : Nat → Nat
  > @[noinline] def callMissing (n : Nat) : Nat := noSuchFunction n
  > END
  $ cat > Usesmissing.lean <<END
  > import Missinglibrary
  > def main (args : List String) : IO Unit :=
  >   IO.println (if args.isEmpty then 0 else callMissing 3)
  > END
  $ "${LEAN:-lean}" -o _lean/Missinglibrary.olean Missinglibrary.lean
  $ ocamlopt_lean -O3 -I _lean Usesmissing.lean -o usesmissing.exe
  $ ./usesmissing.exe
  0
  $ ./usesmissing.exe call > run.log 2>&1
  [2]
  $ grep -o -F "lean_no_such_function, used in callMissing \
  > (Missinglibrary.lean:2), is not implemented in the OxCaml Lean runtime\")" \
  >   run.log
  lean_no_such_function, used in callMissing (Missinglibrary.lean:2), is not implemented in the OxCaml Lean runtime")

The backtrace of the failure lists the declarations of the program that
led to the call.

  $ OCAMLRUNPARAM=b ./usesmissing.exe call > backtrace.log 2>&1
  [2]
  $ grep -o 'Called from Usesmissing.main in file "Usesmissing.lean"' \
  >   backtrace.log
  Called from Usesmissing.main in file "Usesmissing.lean"

A constant is computed when its module is initialised. If its computation
runs the call, the program stops before main, whether or not it uses the
constant. The message states when the call was reached.

  $ cat > Missingconstant.lean <<END
  > @[extern "lean_no_such_function"] opaque noSuchFunction : Unit → Nat
  > def missingConstant : Nat := noSuchFunction ()
  > END
  $ cat > Usesconstant.lean <<END
  > import Missingconstant
  > def main (args : List String) : IO Unit :=
  >   IO.println (if args.isEmpty then 0 else missingConstant)
  > END
  $ "${LEAN:-lean}" -o _lean/Missingconstant.olean Missingconstant.lean
  $ ocamlopt_lean -O3 -I _lean Usesconstant.lean -o usesconstant.exe
  $ ./usesconstant.exe > constant.log 2>&1
  [2]
  $ grep -o -F "lean_no_such_function, used in missingConstant._closed_0 \
  > (Missingconstant.lean:2), is not implemented in the OxCaml Lean runtime; \
  > the call was reached before Lean_program.start, which in a Lean program \
  > is while its modules are initialised\")" constant.log
  lean_no_such_function, used in missingConstant._closed_0 (Missingconstant.lean:2), is not implemented in the OxCaml Lean runtime; the call was reached before Lean_program.start, which in a Lean program is while its modules are initialised")

A function that a module of Lean's own libraries declares is a primitive
of Lean's runtime, whatever its name. It is not taken for a C function of
the program, which the link would not find.

  $ cat > Llvmprimitive.lean <<END
  > import Lean.Compiler.IR.LLVMBindings
  > @[noinline] def count (ctx : Lean.LLVM.Context)
  >     (fn : Lean.LLVM.Value ctx) : BaseIO UInt64 := Lean.LLVM.countParams fn
  > def main : IO Unit := IO.println "hello"
  > END
  $ ocamlopt_lean -O3 -I _lean -c Llvmprimitive.lean > llvm.log 2>&1
  [2]
  $ grep -o -F "in count (Llvmprimitive.lean:2): Lean.LLVM.countParams is \
  > the primitive llvm_count_params, which the OxCaml Lean runtime does not \
  > implement" llvm.log
  in count (Llvmprimitive.lean:2): Lean.LLVM.countParams is the primitive llvm_count_params, which the OxCaml Lean runtime does not implement
  $ ocamlopt_lean -O3 -I _lean -lean-stub-missing-externs -w -223 \
  >   Llvmprimitive.lean -o llvmprimitive.exe
  $ ./llvmprimitive.exe
  hello
