(* TEST
  include eval;
  flags = "-extension runtime_metaprogramming -I ${ocamlsrcdir}/utils";
  native;
*)

#syntax quotations on

(* Evaluated code is compiled in-process and runs in this executable's
   image, so [Eval.eval] must refuse to compile for another codegen variant
   than the one the executable was built for.  Flipping stack checks, or
   poll insertion, is a harmless way to select such a variant. *)

let with_flipped flag =
  flag := not !flag;
  (match (Eval.eval <[ 1 + 2 ]> : int) with
  | n -> Printf.printf "unexpectedly evaluated to %d\n" n
  | exception Failure _ -> print_endline "rejected a mismatched variant");
  flag := not !flag

let () =
  Printf.printf "evaluated with the flags of the executable: %d\n"
    (Eval.eval <[ 1 + 2 ]> : int);
  with_flipped Clflags.stack_checks;
  with_flipped Clflags.poll_insertion
;;
