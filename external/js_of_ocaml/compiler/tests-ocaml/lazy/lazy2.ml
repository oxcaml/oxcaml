(* TEST
 ocamlopt_flags += " -O3 ";
*)

[@@@ocaml.alert "-unsafe_multidomain-use_multicore"]

open Domain

let () =
  let l = lazy (print_string "Lazy Forced\n") in
  let d = spawn (fun () -> Lazy.force l) in
  join d
