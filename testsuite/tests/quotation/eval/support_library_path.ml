(* TEST
  include eval;
  directories += " ${ocamlsrcdir}/stdlib/.//unix";
  libraries += " unix";
  flags = "-extension runtime_metaprogramming";
  setup-ocamlopt.opt-build-env;
  ocamlopt.opt;
*)

#syntax quotations on

(* A program that uses eval and is itself linked with unix.cmxa, one of the
   libraries that the compiler adds for eval: the library must be linked once.
   The directory given for it here is the one where the compiler finds the
   library, spelled in another way. The test only links the program. *)

let run () : int * int = Unix.getpid (), Eval.eval <[ 1 + 2 ]>
