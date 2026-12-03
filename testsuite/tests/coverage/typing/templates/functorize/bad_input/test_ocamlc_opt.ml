(* TEST (* DO NOT EDIT. Instead edit functorize/bad_input/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* Invalid [-functorize] inputs — each must be a parameterised
    compunit whose cmi is on the load path, given once.  Four ways this
    fails:

    1. Parameter module ([-as-parameter]): cmi's [cu] is [None].
    2. Plain module (no [-parameter]): [params] is empty.
    3. Missing cmi: [Persistent_env.Cmi_not_found] rather than a raw
       [Not_found].
    4. Duplicate input, caught by [validate_inputs] before any cmi is
       loaded. *)

 readonly_files = "\
   bad_param_input.reference \
   bad_plain_input.reference \
   bad_input_cmi_not_found.reference \
   bad_dup_input.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p plain bundle";
 script;

 src = "${test_source_directory}/p.mli \
        ${test_source_directory}/p__.ml";
 dst = "p/";
 copy;

 src = "${test_source_directory}/plain.mli \
        ${test_source_directory}/plain.ml";
 dst = "plain/";
 copy;

 set flg_base = "-w -53";
 set flg = "$flg_base -no-alias-deps -nocwd";
 set flg_int_iface = "$flg -w -49";

 (* dune does not pass [-nocwd] to link *)
 set flg_link = "$flg_base -no-alias-deps";

 (* Parameter P (so it gets a [.cmi] with [cu = None]). *)

 flags = "$flg_int_iface";
 module = "p/p__.ml";
 ocamlc.opt;

 flags = "$flg -as-parameter -H p -open-cmi p/p__.cmi";
 module = "p/p.mli";
 ocamlc.opt;

 (* Plain non-parameterised module. *)

 flags = "$flg -I plain";
 module = "plain/plain.mli plain/plain.ml";
 ocamlc.opt;

 {
   (* Case 1: [-functorize P] where P is [-as-parameter]. *)

   flags = "$flg -functorize -I p P";
   module = "";
   program = "bundle/bundle.cmi";
   all_modules = "";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_param_input.output";
   ocamlc.opt;

   compiler_reference2 = "bad_param_input.reference";
   check-ocamlc.opt-output;
 }{
   (* Case 2: [-functorize Plain] where Plain has no parameters. *)

   flags = "$flg -functorize -I plain Plain";
   module = "";
   program = "bundle/bundle.cmi";
   all_modules = "";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_plain_input.output";
   ocamlc.opt;

   compiler_reference2 = "bad_plain_input.reference";
   check-ocamlc.opt-output;
 }{
   (* Case 3: [-functorize No_such_module] where the cmi can't be found. *)

   flags = "$flg -functorize No_such_module";
   module = "";
   program = "bundle/bundle.cmi";
   all_modules = "";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_input_cmi_not_found.output";
   ocamlc.opt;

   compiler_reference2 = "bad_input_cmi_not_found.reference";
   check-ocamlc.opt-output;
 }{
   (* Case 4: duplicate input [-functorize Basic Basic]. *)

   flags = "$flg -functorize Basic Basic";
   module = "";
   program = "bundle/bundle.cmo";
   all_modules = "";
   ocamlc_opt_exit_status = "2";
   compiler_output2 = "bad_dup_input.output";
   ocamlc.opt;

   compiler_reference2 = "bad_dup_input.reference";
   check-ocamlc.opt-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/bad_input/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/bad_input/test_native.ml.
   Copies of ../../dunelike/p__.ml, ../p.mli, ../plain.ml, ../plain.mli, bad_dup_input.reference, bad_input_cmi_not_found.reference, bad_param_input.reference, bad_plain_input.reference from testsuite/tests/templates/functorize/bad_input. *)
