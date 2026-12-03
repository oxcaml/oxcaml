(* TEST
 flambda2;
 ocamlopt_flags = "-Oclassic";
 jsir;
*)

(* Classic mode drops the callee of a direct call to a function that does not
   use its closure, but not that of a function of another unit for the
   JavaScript targets: they call through the closure, and for such a function
   only the call site has it. *)

let () = print_endline "hello"
