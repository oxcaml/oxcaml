(* TEST
 include ocamlcommon;
 readonly_files = "depend_uses_dollar.ml per_file_quotation.ml";
*)

(* Each run of ocamldep in a process starts from its own universe, and not
   from the one that the run before it left. [Makedepend] keeps its list of
   files between runs, so the second run prints the file of the first run
   again. *)

let run universe file =
  Makedepend.run_main
    [| "ocamldep"; "-modules"; "-syntax-quotations"; "-extension-universe";
       universe; file |]

let () =
  let first = run "upstream" "depend_uses_dollar.ml" in
  let second = run "alpha" "per_file_quotation.ml" in
  Printf.printf "%d %d\n" first second
