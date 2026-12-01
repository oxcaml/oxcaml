(* TEST
 set OCAMLLIB = "${test_build_directory}/root";
 tool = "sh ${test_source_directory}/cached_generic_functions_root.sh";
 codegen_variant = "+fp";
 variant_available;
 codegen_variant = "-fp";
 variant_available;
 setup-ocamlopt.byte-build-env;
 script = "${tool} root ${ocamlsrcdir}/stdlib root";
 script;
 compiler = "${ocamlsrcdir} ${ocamlrun} ${ocamlopt_byte}";
 script = "${tool} links ${stdlib} ${compiler}";
 script;
 check-program-output;
 codegen_variant = "+fp";
 setup-ocamlopt.byte-build-env;
 script = "${tool} links ${stdlib} ${compiler}";
 script;
 check-program-output;
 script = "${tool} flat ${stdlib} ${ocamlrun} ${ocamlopt_byte}";
 script;
 reference =
   "${test_source_directory}/cached_generic_functions_root.flat.reference";
 check-program-output;
*)

(* The archive of cached generic functions of a codegen variant is the file
   cached-generic-functions.a of the variant's library tree, and an
   installation does not necessarily have it. This test works in a library
   root of its own, made of links to the installation's, and does the same
   under two variants, of which at most one is base:

   - Without the archive, a link with -use-cached-generic-functions fails
     with an error that gives the command that generates it in the
     variant's tree. That command, run as it is printed, writes the
     archive, and the same link then uses it.
   - The archive may also be named, with -cached-generic-functions-path. A
     build system that names the one in the library root, as it names the
     libraries there, gets the one of the selected variant's tree: the
     archive of the root itself is that of base, which the linker refuses
     for any other variant. A missing archive that is named is an error
     that says which files were looked up, and gives no command.

   The library root may also be the tree of a variant itself, as when
   OCAMLLIB names one. The compiler does not know it: with a copy of the
   tree of the second variant as the root, the error for the missing
   archive of that root gives no command. *)

let apply3 f x y z = (Sys.opaque_identity f) x y z

let add3 x y z = x + y + z

let () = Printf.printf "%d\n%!" (apply3 add3 1 2 3)
