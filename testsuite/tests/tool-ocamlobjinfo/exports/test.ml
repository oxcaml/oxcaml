(* TEST
 readonly_files = "\
   type_dep.mli alias_dep.mli functor_dep.mli arg_dep.mli bound_dep.mli \
   kind_dep.mli hidden_dep.mli indirect_dep.mli unused_dep.mli main.mli \
   param.mli param_user.mli param_arg.mli instance.ml \
 ";
 compile_only = "true";
 setup-ocamlc.byte-build-env;
 all_modules = "\
   type_dep.mli alias_dep.mli functor_dep.mli arg_dep.mli bound_dep.mli \
   kind_dep.mli hidden_dep.mli indirect_dep.mli unused_dep.mli main.mli \
 ";
 ocamlc.byte;
 check-ocamlc.byte-output;
 program = "-null-crc main.cmi";
 ocamlobjinfo;

 flags = "-as-parameter";
 module = "param.mli";
 ocamlc.byte;
 flags = "-parameter Param";
 module = "param_user.mli";
 ocamlc.byte;
 program = "-null-crc param_user.cmi";
 ocamlobjinfo;
 flags = "-as-argument-for Param";
 module = "param_arg.mli";
 ocamlc.byte;
 program = "-null-crc param_arg.cmi";
 ocamlobjinfo;
 flags = "-w -misplaced-attribute";
 module = "instance.ml";
 ocamlc.byte;
 check-ocamlc.byte-output;
 program = "-null-crc instance.cmi";
 ocamlobjinfo;

 check-program-output;
*)
