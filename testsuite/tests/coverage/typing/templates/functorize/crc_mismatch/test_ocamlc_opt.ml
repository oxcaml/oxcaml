(* TEST (* DO NOT EDIT. Instead edit functorize/crc_mismatch/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* CRC mismatches involving [-functorize] bundles:

    1. Bundle's own cmi overwritten between the two [-cmi-file] phases:
       the linker catches the inconsistency.
    2. Dep cmi changed: [basic_pq__.cmi] is recompiled with fewer
       parameters after [User_pq] was compiled against the older CRC —
       Consistbl catches it at functorize time. *)

 readonly_files = "\
   main_crc_mismatch.ml \
   bad_bundle_cmi_overwritten_byte.reference \
   basic_pq.mli basic_pq.ml basic_pq__.ml \
   user_pq.mli user_pq.ml user_pq__.ml \
   bad_dep_cmi_changed.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p q p_int basic util bundle_crc bundle";
 script;

 src = "${test_source_directory}/p.mli \
        ${test_source_directory}/p__.ml";
 dst = "p/";
 copy;

 src = "${test_source_directory}/q.mli \
        ${test_source_directory}/q__.ml";
 dst = "q/";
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

 src = "${test_source_directory}/util.mli \
        ${test_source_directory}/util.ml \
        ${test_source_directory}/util__.ml";
 dst = "util/";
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

 {
   (* ===== Case 1: bundle cmi overwritten between phases ===== *)

   (* Link-time CRC mismatch on the bundle's own cmi: generate
      [bundle_crc.cmi] v1 (Basic+Util), then [bundle_crc.cmo] against
      v1, then overwrite the cmi with v2 (Basic only), compile the
      consumer against v2, and link — the linker should catch the
      [Bundle_crc] CRC inconsistency. *)

   flags = "$flg_int_iface -parameter P -I p";
   module = "basic/basic__.ml";
   ocamlc.opt;

   flags = "$flg -parameter P -I p -H basic -open-cmi basic/basic__.cmi";
   module = "basic/basic.mli basic/basic.ml";
   ocamlc.opt;

   flags = "$flg_int_iface -parameter P -I p";
   module = "util/util__.ml";
   ocamlc.opt;

   flags = "$flg -parameter P -I p -H util -open-cmi util/util__.cmi";
   module = "util/util.mli util/util.ml";
   ocamlc.opt;

   flags = "$flg_int_iface";
   module = "p_int/p_int__.ml";
   ocamlc.opt;

   flags = "$flg -as-argument-for P -I p -H p_int -open-cmi p_int/p_int__.cmi";
   module = "p_int/p_int.mli p_int/p_int.ml";
   ocamlc.opt;

   flags = "$flg -functorize -I p -I basic -I util Basic Util";
   module = "";
   program = "bundle_crc/bundle_crc.cmi";
   all_modules = "";
   ocamlc.opt;

   flags = "$flg -functorize -I p -I basic -I util \
     -cmi-file bundle_crc/bundle_crc.cmi Basic Util";
   module = "";
   program = "bundle_crc/bundle_crc.cmo";
   all_modules = "";
   ocamlc.opt;

   flags = "$flg -functorize -I p -I basic Basic";
   module = "";
   program = "bundle_crc/bundle_crc.cmi";
   all_modules = "";
   ocamlc.opt;

   flags = "$flg -I bundle_crc -I p -I p_int -I basic";
   module = "main_crc_mismatch.ml";
   ocamlc.opt;

   flags = "$flg_link";
   module = "";
   program = "$test_build_directory/test_crc_mismatch.bc";
   all_modules = "\
     basic/basic__.cmo \
     util/util__.cmo \
     basic/basic.cmo \
     util/util.cmo \
     p_int/p_int__.cmo \
     p_int/p_int.cmo \
     bundle_crc/bundle_crc.cmo \
     main_crc_mismatch.cmo \
   ";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_bundle_cmi_overwritten.output";
   ocamlc.opt;

   compiler_reference2 = "bad_bundle_cmi_overwritten_byte.reference";
   check-ocamlc.opt-output;
 }{
   (* ===== Case 2: dep cmi changed ===== *)

   (* Parameter Q. *)

   flags = "$flg_int_iface";
   module = "q/q__.ml";
   ocamlc.opt;

   flags = "$flg -as-parameter -H q -open-cmi q/q__.cmi";
   module = "q/q.mli";
   ocamlc.opt;

   (* [Basic_pq] is compiled with -parameter P -parameter Q first. *)

   flags = "$flg_int_iface -parameter P -parameter Q -I p -I q";
   module = "basic_pq__.ml";
   ocamlc.opt;

   flags = "$flg -parameter P -parameter Q -I . -I p -I q \
     -open-cmi basic_pq__.cmi";
   module = "basic_pq.mli basic_pq.ml";
   ocamlc.opt;

   (* [User_pq] references [Basic_pq] from a -parameter P -parameter Q
      context — records [Basic_pq__]'s CRC v1. *)

   flags = "$flg_int_iface -parameter P -parameter Q -I p -I q";
   module = "user_pq__.ml";
   ocamlc.opt;

   flags = "$flg -parameter P -parameter Q -I . -I p -I q \
     -open-cmi user_pq__.cmi";
   module = "user_pq.mli user_pq.ml";
   ocamlc.opt;

   (* Recompile [Basic_pq] with only -parameter P, overwriting [basic_pq__]'s
      cmi (v2 with a different CRC). *)

   flags = "$flg_int_iface -parameter P -I p";
   module = "basic_pq__.ml";
   ocamlc.opt;

   flags = "$flg -parameter P -I . -I p -open-cmi basic_pq__.cmi";
   module = "basic_pq.mli basic_pq.ml";
   ocamlc.opt;

   flags = "$flg -functorize -I . -I p -I q User_pq";
   module = "";
   program = "bundle/bundle.cmi";
   all_modules = "";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_dep_cmi_changed.output";
   ocamlc.opt;

   compiler_reference2 = "bad_dep_cmi_changed.reference";
   check-ocamlc.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/crc_mismatch/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/crc_mismatch/test_byte.ml.
   Copies of ../../dunelike/basic.ml, ../../dunelike/basic.mli, ../../dunelike/basic__.ml, ../../dunelike/p__.ml, ../../dunelike/p_int.ml, ../../dunelike/p_int.mli, ../../dunelike/p_int__.ml, ../../dunelike/q.mli, ../../dunelike/q__.ml, ../../dunelike/util.ml, ../../dunelike/util.mli, ../../dunelike/util__.ml, ../p.mli, bad_bundle_cmi_overwritten_byte.reference, bad_dep_cmi_changed.reference, basic_pq.ml, basic_pq.mli, basic_pq__.ml, main_crc_mismatch.ml, user_pq.ml, user_pq.mli, user_pq__.ml from testsuite/tests/templates/functorize/crc_mismatch. *)
