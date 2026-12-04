(* TEST
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 flags = "-I ${ocamlsrcdir}/stdlib/unix ${ocamlsrcdir}/stdlib/unix/unix.cmxa";
 {
   native;
 }{
   split [
   | codegen_variant = "base";
   | codegen_variant = "fp";
   | codegen_variant = "sc";
   | codegen_variant = "poll";
   | codegen_variant = "fp-sc";
   | codegen_variant = "fp-poll";
   | codegen_variant = "poll-sc";
   | codegen_variant = "fp-poll-sc";
   | codegen_variant = "asan-fp";
   | codegen_variant = "asan-fp-poll";
   ]
   variant_available;
   compiler_directory_suffix = ".${codegen_variant}";
   native;
 }
*)

(* Build systems name the libraries of the installation by path inside the
   library root, whatever the codegen variant: here the root is the
   one OCAMLLIB names, and the unix library is given as an include directory
   and as an archive, both inside it.  The compiler has to use the copies in
   the tree of the variant it compiles for (the first block is the variant
   of the test run; the alternatives of the second each select one).  The
   call below needs unix.cmx when it is compiled, and the link needs
   unix.cmxa: with the root's copies, one or the other is refused. *)

let () =
  Unix.handle_unix_error
    (fun () -> Printf.printf "pid > 0: %b\n" (Unix.getpid () > 0))
    ()
