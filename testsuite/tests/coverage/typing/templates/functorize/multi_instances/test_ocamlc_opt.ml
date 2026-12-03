(* TEST (* DO NOT EDIT. Instead edit functorize/multi_instances/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* Type identity across bundle applications. *)

 readonly_files = "\
   basic_opaque.mli basic_opaque.ml fancy_opaque.mli fancy_opaque.ml \
   basic_transparent.ml fancy_transparent.ml \
   basic_pfree.mli basic_pfree.ml \
   p_int_alt.mli p_int_alt.ml \
   main_functorize_share.ml test_functorize_share.reference \
   main_functorize_type_share.ml test_functorize_type_share.reference \
   main_instance_state.ml test_instance_state.reference \
   main_intf_sig.ml test_intf_sig.reference \
   bad_intf_sig_mismatch.ml bad_intf_sig_mismatch.reference \
   bad_mix_share.ml \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p p_int p_int_alt basic_opaque fancy_opaque \
                 basic_transparent fancy_transparent \
                 basic_pfree bundle_opaque bundle2 bundle_pfree";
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

 src = "basic_opaque.mli basic_opaque.ml";
 dst = "basic_opaque/";
 copy;

 src = "fancy_opaque.mli fancy_opaque.ml";
 dst = "fancy_opaque/";
 copy;

 src = "basic_transparent.ml";
 dst = "basic_transparent/";
 copy;

 src = "fancy_transparent.ml";
 dst = "fancy_transparent/";
 copy;

 src = "basic_pfree.mli basic_pfree.ml";
 dst = "basic_pfree/";
 copy;

 src = "p_int_alt.mli p_int_alt.ml";
 dst = "p_int_alt/";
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

 (* [P_int] argument for P. *)

 flags = "$flg_int_iface";
 module = "p_int/p_int__.ml";
 ocamlc.opt;

 flags = "$flg -as-argument-for P -I p -H p_int -open-cmi p_int/p_int__.cmi";
 module = "p_int/p_int.mli p_int/p_int.ml";
 ocamlc.opt;

 (* Second argument for P, distinct identity from [P_int]. *)

 flags = "$flg -as-argument-for P -I p -I p_int_alt";
 module = "p_int_alt/p_int_alt.mli p_int_alt/p_int_alt.ml";
 ocamlc.opt;

 (* [Basic_pfree]: P-parameterised, P-free sig. *)

 flags = "$flg -parameter P -I p -I basic_pfree";
 module = "basic_pfree/basic_pfree.mli basic_pfree/basic_pfree.ml";
 ocamlc.opt;

 (* [Basic_opaque] (abstract [t] with counter). *)

 flags = "$flg -parameter P -I p -I basic_opaque";
 module = "basic_opaque/basic_opaque.mli basic_opaque/basic_opaque.ml";
 ocamlc.opt;

 (* [Fancy_opaque]: [type t = Basic_opaque.t]. *)

 flags = "$flg -parameter P -I p -I basic_opaque -I fancy_opaque";
 module = "fancy_opaque/fancy_opaque.mli fancy_opaque/fancy_opaque.ml";
 ocamlc.opt;

 (* [Basic_transparent] and [Fancy_transparent]: transparent [type t = P.t]. *)

 flags = "$flg -parameter P -I p";
 module = "basic_transparent/basic_transparent.ml";
 ocamlc.opt;

 flags = "$flg -parameter P -I p";
 module = "fancy_transparent/fancy_transparent.ml";
 ocamlc.opt;

 (* Bundle the two flavours.  The opaque inputs are deliberately listed
    in reverse dependency order ([Fancy_opaque] depends on
    [Basic_opaque]): [-functorize] re-orders them topologically. *)

 flags = "$flg -functorize -I p -I basic_opaque -I fancy_opaque \
   Fancy_opaque Basic_opaque";
 module = "";
 program = "bundle_opaque/bundle_opaque.cmo";
 all_modules = "";
 ocamlc.opt;

 flags = "$flg -functorize -I p -I basic_transparent -I fancy_transparent \
   Basic_transparent Fancy_transparent";
 module = "";
 program = "bundle2/bundle2.cmo";
 all_modules = "";
 ocamlc.opt;

 flags = "$flg -functorize -I p -I basic_pfree Basic_pfree";
 module = "";
 program = "bundle_pfree/bundle_pfree.cmo";
 all_modules = "";
 ocamlc.opt;

 {
   (* (1) Positive: transparent sharing — within one [R = Make(P_int)()]
      and also across [R1 = Make(P_int)()], [R2 = Make(P_int)()]. *)

   flags = "$flg -I bundle2 -I p -I p_int -I basic_transparent \
     -I fancy_transparent";
   module = "main_functorize_share.ml";
   ocamlc.opt;

   flags = "$flg_link";
   module = "";
   program = "$test_build_directory/test_functorize_share.bc";
   all_modules = "\
     basic_transparent/basic_transparent.cmo \
     fancy_transparent/fancy_transparent.cmo \
     p_int/p_int__.cmo \
     p_int/p_int.cmo \
     bundle2/bundle2.cmo \
     main_functorize_share.cmo \
   ";
   ocamlc.opt;

   stdout = "test_functorize_share.output";
   stderr = "test_functorize_share.output";
   output = "test_functorize_share.output";
   run;

   reference = "test_functorize_share.reference";
   check-program-output;
 }{
   (* (2) Positive: abstract+eq sharing — within one [R = Make(P_int)()]. *)

   flags = "$flg -I bundle_opaque -I p -I p_int -I basic_opaque -I fancy_opaque";
   module = "main_functorize_type_share.ml";
   ocamlc.opt;

   flags = "$flg_link";
   module = "";
   program = "$test_build_directory/test_functorize_type_share.bc";
   all_modules = "\
     basic_opaque/basic_opaque.cmo \
     fancy_opaque/fancy_opaque.cmo \
     p_int/p_int__.cmo \
     p_int/p_int.cmo \
     bundle_opaque/bundle_opaque.cmo \
     main_functorize_type_share.cmo \
   ";
   ocamlc.opt;

   stdout = "test_functorize_type_share.output";
   stderr = "test_functorize_type_share.output";
   output = "test_functorize_type_share.output";
   run;

   reference = "test_functorize_type_share.reference";
   check-program-output;
 }{
   (* (3) Instance independence — each [Make] application has its own
      counter. *)

   flags = "$flg -I bundle_opaque -I p -I p_int -I basic_opaque -I fancy_opaque";
   module = "main_instance_state.ml";
   ocamlc.opt;

   flags = "$flg_link";
   module = "";
   program = "$test_build_directory/test_instance_state.bc";
   all_modules = "\
     basic_opaque/basic_opaque.cmo \
     fancy_opaque/fancy_opaque.cmo \
     p_int/p_int__.cmo \
     p_int/p_int.cmo \
     bundle_opaque/bundle_opaque.cmo \
     main_instance_state.cmo \
   ";
   ocamlc.opt;

   stdout = "test_instance_state.output";
   stderr = "test_instance_state.output";
   output = "test_instance_state.output";
   run;

   reference = "test_instance_state.reference";
   check-program-output;
 }{
   (* (4) [Make(M0)()] satisfies [Intf(M1).S] when the bundle sig is
      P-free. *)

   flags = "$flg -I bundle_pfree -I p -I p_int -I p_int_alt -I basic_pfree";
   module = "main_intf_sig.ml";
   ocamlc.opt;

   flags = "$flg_link";
   module = "";
   program = "$test_build_directory/test_intf_sig.bc";
   all_modules = "\
     basic_pfree/basic_pfree.cmo \
     p_int/p_int__.cmo \
     p_int/p_int.cmo \
     p_int_alt/p_int_alt.cmo \
     bundle_pfree/bundle_pfree.cmo \
     main_intf_sig.cmo \
   ";
   ocamlc.opt;

   stdout = "test_intf_sig.output";
   stderr = "test_intf_sig.output";
   output = "test_intf_sig.output";
   run;

   reference = "test_intf_sig.reference";
   check-program-output;
 }{
   (* (5) [Make(M0)()] does NOT satisfy [Intf(M1).S] when the bundle sig
      references [P] (here [Basic_transparent.t = P.t]). *)

   flags = "$flg -I bundle2 -I p -I p_int -I p_int_alt \
     -I basic_transparent -I fancy_transparent";
   module = "bad_intf_sig_mismatch.ml";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_intf_sig_mismatch.output";
   ocamlc.opt;

   compiler_reference2 = "bad_intf_sig_mismatch.reference";
   check-ocamlc.opt-output;
 }{
   (* (6) Negative: a value from [R1 = Make(P_int)()] cannot be used
      where an [R2 = Make(P_int)()] value is expected — each [Make]
      application gives fresh abstract types. *)

   flags = "$flg -I bundle_opaque -I p -I p_int -I basic_opaque -I fancy_opaque";
   module = "bad_mix_share.ml";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/multi_instances/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/multi_instances/test_byte.ml.
   Copies of ../../dunelike/p__.ml, ../../dunelike/p_int.ml, ../../dunelike/p_int.mli, ../../dunelike/p_int__.ml, ../p.mli, bad_intf_sig_mismatch.ml, bad_intf_sig_mismatch.reference, bad_mix_share.ml, basic_opaque.ml, basic_opaque.mli, basic_pfree.ml, basic_pfree.mli, basic_transparent.ml, fancy_opaque.ml, fancy_opaque.mli, fancy_transparent.ml, main_functorize_share.ml, main_functorize_type_share.ml, main_instance_state.ml, main_intf_sig.ml, p_int_alt.ml, p_int_alt.mli, test_functorize_share.reference, test_functorize_type_share.reference, test_instance_state.reference, test_intf_sig.reference from testsuite/tests/templates/functorize/multi_instances. *)
