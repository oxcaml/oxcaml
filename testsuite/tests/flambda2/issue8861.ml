(* TEST
   flambda2;
   ocamlopt_flags += "-O2";
   native;
 *)

(* from https://github.com/oxcaml/oxcaml/issues/8861 *)

let deliver nice =
  match
    (if Sys.opaque_identity nice then `Gift (0, 1) else `Reindeer (0, 0))
  with
  | `Scrooge _ -> 0
  | `Gift _ -> 2
  | `Reindeer _ -> 1
  | `Coal c -> c

let () = print_int (deliver true)
