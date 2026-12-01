(* TEST
  include eval;
  flags = "-extension runtime_metaprogramming -I ${ocamlsrcdir}/utils";
  native;
*)

#syntax quotations on

(* Evaluated code is compiled in-process and runs in this executable's
   image, so [Eval.eval] must refuse to compile for another codegen variant
   than the one the executable was built for.  Flipping stack checks, or
   poll insertion, is a harmless way to select such a variant.  The refusal
   names the variant that the flags select: a failure that does not is
   printed as it is. *)

let contains ~part message =
  let rec search i =
    i + String.length part <= String.length message
    && (String.equal (String.sub message i (String.length part)) part
       || search (i + 1))
  in
  search 0

let with_flipped flag =
  flag := not !flag;
  let refusal =
    Printf.sprintf "phrases for variant '%s' into"
      (Codegen_variant.to_string (Codegen_variant.flags_variant ()))
  in
  (match (Eval.eval <[ 1 + 2 ]> : int) with
  | n -> Printf.printf "unexpectedly evaluated to %d\n" n
  | exception Failure message ->
    if contains ~part:refusal message
    then print_endline "rejected a mismatched variant"
    else print_endline ("failed for another reason: " ^ message));
  flag := not !flag

let () =
  Printf.printf "evaluated with the flags of the executable: %d\n"
    (Eval.eval <[ 1 + 2 ]> : int);
  with_flipped Clflags.stack_checks;
  with_flipped Clflags.poll_insertion
;;
