(* TEST
  include eval;
  flags = "-extension runtime_metaprogramming -I ${ocamlsrcdir}/utils";
  native;
*)

#syntax quotations on

(* Evaluated code is loaded by the JIT, which takes it from the native
   backend as that backend emits it.  The LLVM backend writes an object
   file instead, so evaluation must refuse it, and say that it is the
   backend to change. *)

let () =
  Clflags.llvm_backend := true;
  match (Eval.eval <[ 1 + 2 ]> : int) with
  | n -> Printf.printf "unexpectedly evaluated to %d\n" n
  | exception Failure message -> print_endline message
;;
