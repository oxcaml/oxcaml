(* TEST (* DO NOT EDIT. Instead edit functorize/uses_plain/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* Non-bundleable deps of a parameterised input: neither a plain
    compunit ([Plain]) nor a fully-instantiated instance ([Basic-P_int])
    appears in [uses_plain]'s [bound_globals], so both stay as global
    references — the bundle's sig is just
    [functor (P) () -> sig module Uses_plain end]. *)

 readonly_files = "\
   uses_plain.ml main_uses_plain.ml print_bundle_sig.ml \
   test_functorize_uses_plain.reference \
   print_bundle_sig.inferred.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p p_int basic instances plain uses_plain bundle_uses_plain";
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

 src = "${test_source_directory}/basic.mli \
        ${test_source_directory}/basic.ml \
        ${test_source_directory}/basic__.ml";
 dst = "basic/";
 copy;

 src = "${test_source_directory}/plain.mli \
        ${test_source_directory}/plain.ml";
 dst = "plain/";
 copy;

 src = "uses_plain.ml";
 dst = "uses_plain/";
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

 (* [P_int] is an argument for P. *)

 flags = "$flg_int_iface";
 module = "p_int/p_int__.ml";
 ocamlc.opt;

 flags = "$flg -as-argument-for P -I p -H p_int -open-cmi p_int/p_int__.cmi";
 module = "p_int/p_int.mli p_int/p_int.ml";
 ocamlc.opt;

 (* [Basic] parameterised by P. *)

 flags = "$flg_int_iface -parameter P -I p";
 module = "basic/basic__.ml";
 ocamlc.opt;

 flags = "$flg -parameter P -I p -H basic -open-cmi basic/basic__.cmi";
 module = "basic/basic.mli basic/basic.ml";
 ocamlc.opt;

 (* Produce the fully-instantiated [Basic-P_int] via [-instantiate]
    (both the [Basic__] prelude and [Basic] body instances). *)

 flags = "$flg -I p -I p_int -I basic -instantiate";
 module = "";
 program = "instances/basic__-P_int.cmo";
 all_modules = "basic/basic__.cmo p_int/p_int.cmo";
 ocamlc.opt;

 flags = "$flg -I p -I p_int -I basic -instantiate";
 module = "";
 program = "instances/basic-P_int.cmo";
 all_modules = "basic/basic.cmo p_int/p_int.cmo";
 ocamlc.opt;

 (* [Plain] is non-parameterised. *)

 flags = "$flg -I plain";
 module = "plain/plain.mli plain/plain.ml";
 ocamlc.opt;

 (* [Uses_plain] references [Plain] and [Basic-P_int]; neither shows up
    in its cmi [bound_globals]. *)

 flags = "$flg -parameter P -I p -I p_int -I plain -I basic -I instances \
   -I uses_plain";
 module = "uses_plain/uses_plain.ml";
 ocamlc.opt;

 (* Bundle [Uses_plain] only — [Plain] and [Basic-P_int] are left as
    global references. *)

 flags = "$flg -functorize -I p -I plain -I basic -I instances \
   -I uses_plain Uses_plain";
 module = "";
 program = "bundle_uses_plain/bundle_uses_plain.cmo";
 all_modules = "";
 ocamlc.opt;

 (* Consumer. *)

 flags = "$flg -I bundle_uses_plain -I p -I p_int -I plain -I basic \
   -I instances";
 module = "main_uses_plain.ml";
 ocamlc.opt;

 flags = "$flg_link";
 module = "";
 program = "$test_build_directory/test_functorize_uses_plain.bc";
 all_modules = "\
   plain/plain.cmo \
   basic/basic__.cmo \
   basic/basic.cmo \
   p_int/p_int__.cmo \
   p_int/p_int.cmo \
   instances/basic__-P_int.cmo \
   instances/basic-P_int.cmo \
   uses_plain/uses_plain.cmo \
   bundle_uses_plain/bundle_uses_plain.cmo \
   main_uses_plain.cmo \
 ";
 ocamlc.opt;

 stdout = "test_functorize_uses_plain.output";
 stderr = "test_functorize_uses_plain.output";
 output = "test_functorize_uses_plain.output";
 run;

 reference = "test_functorize_uses_plain.reference";
 check-program-output;

 (* Verify the bundle's expanded signature: [Bundle_uses_plain.Intf(P_int).S]
    refers to [Plain] and [Basic[P:P_int]] as global paths, not as bundled
    modules. *)

 flags = "$flg -i -I bundle_uses_plain -I p -I p_int -I plain -I basic \
   -I instances";
 module = "print_bundle_sig.ml";
 compiler_output2 = "print_bundle_sig.inferred.output";
 ocamlc.opt;

 compiler_reference2 = "print_bundle_sig.inferred.reference";
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/uses_plain/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/uses_plain/test_byte.ml.
   Copies of ../../dunelike/basic.ml, ../../dunelike/basic.mli, ../../dunelike/basic__.ml, ../../dunelike/p__.ml, ../../dunelike/p_int.ml, ../../dunelike/p_int.mli, ../../dunelike/p_int__.ml, ../p.mli, ../plain.ml, ../plain.mli, main_uses_plain.ml, print_bundle_sig.inferred.reference, print_bundle_sig.ml, test_functorize_uses_plain.reference, uses_plain.ml from testsuite/tests/templates/functorize/uses_plain. *)
