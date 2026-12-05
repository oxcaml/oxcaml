(* TEST (* DO NOT EDIT. Instead edit functorize/bad_deps/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* Ill-formed transitive dep in an input's [bound_globals]: the input
    loads but its dep cmi is missing ([Basic.cmi] deleted after
    [Derived] was compiled against it) — surfaces
    [Persistent_env.Cmi_not_found]. *)

 readonly_files = "\
   derived.mli derived.ml \
   bad_dep_cmi_not_found.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p basic derived bundle";
 script;

 src = "${test_source_directory}/p.mli \
        ${test_source_directory}/p__.ml";
 dst = "p/";
 copy;

 src = "${test_source_directory}/basic.mli \
        ${test_source_directory}/basic.ml \
        ${test_source_directory}/basic__.ml";
 dst = "basic/";
 copy;

 src = "derived.mli derived.ml";
 dst = "derived/";
 copy;

 set flg_base = "-w -53";
 set flg = "$flg_base -no-alias-deps -nocwd";
 set flg_int_iface = "$flg -w -49";

 (* dune does not pass [-nocwd] to link *)
 set flg_link = "$flg_base -no-alias-deps";

 (* Parameter P. *)

 flags = "$flg_int_iface";
 module = "p/p__.ml";
 ocamlc.opt;

 flags = "$flg -as-parameter -H p -open-cmi p/p__.cmi";
 module = "p/p.mli";
 ocamlc.opt;

 flags = "$flg_int_iface -parameter P -I p";
 module = "basic/basic__.ml";
 ocamlc.opt;

 flags = "$flg -parameter P -I p -H basic -open-cmi basic/basic__.cmi";
 module = "basic/basic.mli basic/basic.ml";
 ocamlc.opt;

 flags = "$flg -parameter P -I p -I basic -I derived";
 module = "derived/derived.mli derived/derived.ml";
 ocamlc.opt;

 (* Remove [Basic.cmi] so it's no longer loadable; [Derived.cmi]'s recorded
    dep on [Basic] is now unsatisfiable. *)
 script = "rm basic/basic.cmi";
 script;

 flags = "$flg -functorize -I p -I basic -I derived Derived";
 module = "";
 program = "bundle/bundle.cmi";
 all_modules = "";
 ocamlc_opt_exit_status = "2";
 compiler_output2 = "bad_dep_cmi_not_found.output";
 ocamlc.opt;

 compiler_reference2 = "bad_dep_cmi_not_found.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/bad_deps/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/bad_deps/test_native.ml.
   Copies of ../../dunelike/basic.ml, ../../dunelike/basic.mli, ../../dunelike/basic__.ml, ../../dunelike/p__.ml, ../p.mli, bad_dep_cmi_not_found.reference, derived.ml, derived.mli from testsuite/tests/templates/functorize/bad_deps. *)
