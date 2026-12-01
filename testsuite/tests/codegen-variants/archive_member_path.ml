(* TEST
 set OCAMLLIB = "${ocamlsrcdir}/stdlib";
 flags = "-a ${ocamlsrcdir}/stdlib/std_exit.cmx";
 all_modules = "";
 program = "${test_build_directory}/archive.cmxa";
 {
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   check-ocamlopt.byte-output;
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
   setup-ocamlopt.byte-build-env;
   ocamlopt.byte;
   check-ocamlopt.byte-output;
   script = "sh ${test_source_directory}/archive_member_path.sh \
     ${codegen_variant}";
   script;
   check-program-output;
 }
*)

(* A unit given to ocamlopt -a by a path inside the library root
   (here the root OCAMLLIB names) is taken from the tree of the variant
   being compiled, like an input of a link: the root's std_exit.cmx
   would be refused under every other variant. The script looks at what
   the archive got: the unit of the variant's tree, with its fingerprint
   and its link-time guards. *)
