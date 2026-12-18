(* TEST
 readonly_files = "ocaml_compiler_internal_params per_file_upstream.ml per_file_oxcaml.ml per_file_quotation.ml per_file_member.ml per_file_pack.mli per_file_alpha.ml";
 setup-ocamlc.byte-build-env;
 set OCAMLLIB = "${test_build_directory}";
 commandline = "-nostdlib -I ${stdlib} -c per_file_upstream.ml per_file_oxcaml.ml";
 ocamlc.byte;
 commandline = "-depend -modules -syntax-quotations per_file_upstream.ml per_file_quotation.ml";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -c per_file_member.ml per_file_pack.mli";
 ocamlc.byte;
 commandline = "-nostdlib -I ${stdlib} -extension-universe no_extensions -pack -o per_file_pack.cmo per_file_member.cmo per_file_alpha.ml";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* The file [ocaml_compiler_internal_params] sets the universe
   [no_extensions] for [per_file_upstream.ml] only. The file after it on the
   command line is in the universe of the command line again, for the compiler
   and for ocamldep.

   It also sets the universe [alpha] for [per_file_alpha.ml] only. The pack
   that follows that file is in the universe of the command line again:
   [per_file_member.cmo] matches [per_file_pack.mli] in [no_extensions]
   only. *)
