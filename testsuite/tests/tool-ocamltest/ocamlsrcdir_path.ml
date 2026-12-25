(* TEST
 file = "${ocamlsrcdir}/stdlib";
 file-exists;
*)

(* A path that a test builds from [${ocamlsrcdir}] exists only where there is
   a source tree. The tests that dune runs on the boot compiler have none,
   and no override reaches such a path: there this test must be listed as
   unavailable, not run with a placeholder for the directory. *)
