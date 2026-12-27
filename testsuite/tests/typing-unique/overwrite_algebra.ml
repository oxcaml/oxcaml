(* TEST
 include ocamlcommon;
 native;
*)

let () = Uniqueness_analysis.For_testing.check_overwrites_algebra ()
