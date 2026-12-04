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
*)

(* The archive of cached generic functions of a codegen variant is the file
   cached-generic-functions.a of the variant's library tree, and an
   installation does not necessarily have it. This test works in a library
   root of its own, made of links to the installation's, and does the same
   under two variants, of which at most one is base:

   - The generator writes the archive of the variant that it is given by
     name, and a link with -use-cached-generic-functions then uses the
     archive of the variant's tree.
   - The archive may also be named, with -cached-generic-functions-path. A
     build system that names the one in the library root, as it names the
     libraries there, gets the one of the selected variant's tree: the
     archive of the root itself is that of base, which the linker refuses
     for any other variant. *)

let apply3 f x y z = (Sys.opaque_identity f) x y z

let add3 x y z = x + y + z

let () = Printf.printf "%d\n%!" (apply3 add3 1 2 3)
