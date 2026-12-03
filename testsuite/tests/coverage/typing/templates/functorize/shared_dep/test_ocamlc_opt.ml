(* TEST (* DO NOT EDIT. Instead edit functorize/shared_dep/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* Within a single [Bundle.Make (P_int) ()] application, [Stateful[P:P]]
    (a non-complete transitive dependency of both [Bar1] and [Bar2]) is
    [bind_local_instance]'d once and shared via the [module_map] cache
    — [Bar1] and [Bar2] see the same counter. *)

 readonly_files = "\
   stateful.mli stateful.ml \
   bar1.mli bar1.ml \
   bar2.mli bar2.ml \
   main_shared.ml test_shared.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p p_int stateful bar1 bar2 bundle_shared";
 script;

 src = "${test_source_directory}/p.mli \
        ${test_source_directory}/p__.ml";
 dst = "p/";
 copy;

 src = "${test_source_directory}/p_int.mli \
        ${test_source_directory}/p_int.ml \
        ${test_source_directory}/p_int__.ml";
 dst = "p_int/";
 copy;

 src = "stateful.mli stateful.ml"; dst = "stateful/"; copy;
 src = "bar1.mli bar1.ml";         dst = "bar1/";     copy;
 src = "bar2.mli bar2.ml";         dst = "bar2/";     copy;

 set flg_base = "-w -53";
 set flg = "$flg_base -no-alias-deps -nocwd";
 set flg_int_iface = "$flg -w -49";

 (* dune does not pass [-nocwd] to link *)
 set flg_link = "$flg_base -no-alias-deps";

 (* Step 1: parameter [P] and argument [P_int]. *)

 flags = "$flg_int_iface";
 module = "p/p__.ml";
 ocamlc.opt;

 flags = "$flg -as-parameter -H p -open-cmi p/p__.cmi";
 module = "p/p.mli";
 ocamlc.opt;

 flags = "$flg_int_iface";
 module = "p_int/p_int__.ml";
 ocamlc.opt;

 flags = "$flg -as-argument-for P -I p -H p_int -open-cmi p_int/p_int__.cmi";
 module = "p_int/p_int.mli p_int/p_int.ml";
 ocamlc.opt;

 (* Step 2: build [Stateful], parameterised by [P] — has a module-level
    counter. *)

 flags = "$flg -parameter P -I p -I stateful";
 module = "stateful/stateful.mli stateful/stateful.ml";
 ocamlc.opt;

 (* Step 3: build [Bar1] and [Bar2] — both parameterised by [P], both
    depend on [Stateful] (which becomes a runtime parameter of each). *)

 flags = "$flg -parameter P -I p -I stateful -I bar1";
 module = "bar1/bar1.mli bar1/bar1.ml";
 ocamlc.opt;

 flags = "$flg -parameter P -I p -I stateful -I bar2";
 module = "bar2/bar2.mli bar2/bar2.ml";
 ocamlc.opt;

 (* Step 4: functorize [Bar1] and [Bar2] together.  [Stateful[P:P]] is
    a transitive dependency of both; the [module_map] cache ensures it
    is bound once inside the bundle's [Make] and shared. *)

 flags = "$flg -functorize -I p -I stateful -I bar1 -I bar2 Bar1 Bar2";
 module = "";
 program = "bundle_shared/bundle.cmo";
 all_modules = "";
 ocamlc.opt;

 (* Step 5: verify that [Bar1] and [Bar2] observe the same shared
    counter. *)

 flags = "$flg -I bundle_shared -I p -I p_int -I stateful -I bar1 -I bar2";
 module = "main_shared.ml";
 ocamlc.opt;

 flags = "$flg_link";
 module = "";
 program = "$test_build_directory/test_shared.bc";
 all_modules = "\
   p_int/p_int__.cmo \
   p_int/p_int.cmo \
   stateful/stateful.cmo \
   bar1/bar1.cmo \
   bar2/bar2.cmo \
   bundle_shared/bundle.cmo \
   main_shared.cmo \
 ";
 ocamlc.opt;

 stdout = "test_shared.output";
 stderr = "test_shared.output";
 output = "test_shared.output";
 run;

 reference = "test_shared.reference";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/shared_dep/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/shared_dep/test_byte.ml.
   Copies of ../../dunelike/p__.ml, ../../dunelike/p_int.ml, ../../dunelike/p_int.mli, ../../dunelike/p_int__.ml, ../p.mli, bar1.ml, bar1.mli, bar2.ml, bar2.mli, main_shared.ml, stateful.ml, stateful.mli, test_shared.reference from testsuite/tests/templates/functorize/shared_dep. *)
