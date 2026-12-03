(* TEST (* DO NOT EDIT. Instead edit functorize/instance_arg/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* [User] (a member of a [-parameter P] library) references the complete
    instance [Lib_q[Q:Q_impl]] through a pure alias in its prelude
    [user__.ml].  Under [-no-alias-deps] the prelude's cmi records the
    reference approximately, with the arg value over-approximated as
    [Q_impl{P}].  The functorizer must complete the value against
    q_impl.cmi (no parameters), recognise [Lib_q[Q:Q_impl]] as static,
    and leave it as a global reference instead of bundling it. *)

 readonly_files = "\
   lib_q.mli lib_q.ml \
   user.mli user.ml user__.ml \
   main_instance_arg.ml test_instance_arg.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p p_int q q_impl lib_q user instances bundle";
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

 src = "${test_source_directory}/q.mli \
        ${test_source_directory}/q__.ml";
 dst = "q/";
 copy;

 src = "${test_source_directory}/q_impl.ml \
        ${test_source_directory}/q_impl__.ml";
 dst = "q_impl/";
 copy;

 src = "lib_q.mli lib_q.ml";       dst = "lib_q/";  copy;
 src = "user.mli user.ml user__.ml"; dst = "user/"; copy;

 set flg_base = "-w -53";
 set flg = "$flg_base -no-alias-deps -nocwd";
 set flg_int_iface = "$flg -w -49";

 (* dune does not pass [-nocwd] to link *)
 set flg_link = "$flg_base -no-alias-deps";

 (* Step 1: parameters [P] and [Q]; arguments [P_int] and [Q_impl]. *)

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

 flags = "$flg_int_iface";
 module = "q/q__.ml";
 ocamlc.opt;

 flags = "$flg -as-parameter -H q -open-cmi q/q__.cmi";
 module = "q/q.mli";
 ocamlc.opt;

 flags = "$flg_int_iface";
 module = "q_impl/q_impl__.ml";
 ocamlc.opt;

 flags = "$flg -as-argument-for Q -I q -H q_impl \
   -open-cmi q_impl/q_impl__.cmi";
 module = "q_impl/q_impl.ml";
 ocamlc.opt;

 (* Step 2: build [Lib_q], parameterised by [Q]. *)

 flags = "$flg -parameter Q -I q -I lib_q";
 module = "lib_q/lib_q.mli lib_q/lib_q.ml";
 ocamlc.opt;

 (* Step 3: pre-instantiate [Lib_q[Q:Q_impl]] into [instances/]. *)

 flags = "$flg -I q -I q_impl -I lib_q -instantiate";
 module = "";
 program = "instances/lib_q-Q_impl.cmo";
 all_modules = "lib_q/lib_q.cmo q_impl/q_impl.cmo";
 ocamlc.opt;

 (* Step 4: build [User] (parameterised by [P]) whose prelude
    pure-aliases [Lib_q(Q)(Q_impl)] and whose body uses the alias. *)

 flags = "$flg_int_iface -parameter P -I q -I q_impl -I lib_q -I instances";
 module = "user/user__.ml";
 ocamlc.opt;

 flags = "$flg -parameter P -I p -I q -I q_impl -I lib_q -I instances \
   -H user -open-cmi user/user__.cmi";
 module = "user/user.mli user/user.ml";
 ocamlc.opt;

 (* Step 5: functorize [User].  [User__]'s approximate reference
    [Lib_q[Q:Q_impl{P}]] is completed to the static [Lib_q[Q:Q_impl]]
    and left as a global reference. *)

 flags = "$flg -functorize -I p -I q -I q_impl -I lib_q -I instances \
   -I user User";
 module = "";
 program = "bundle/bundle.cmo";
 all_modules = "";
 ocamlc.opt;

 (* Step 6: consume the bundle. *)

 flags = "$flg -I bundle -I p -I p_int -I q -I q_impl -I lib_q \
   -I instances -I user";
 module = "main_instance_arg.ml";
 ocamlc.opt;

 flags = "$flg_link";
 module = "";
 program = "$test_build_directory/test_instance_arg.bc";
 all_modules = "\
   q_impl/q_impl__.cmo \
   q_impl/q_impl.cmo \
   lib_q/lib_q.cmo \
   instances/lib_q-Q_impl.cmo \
   p_int/p_int__.cmo \
   p_int/p_int.cmo \
   user/user__.cmo \
   user/user.cmo \
   bundle/bundle.cmo \
   main_instance_arg.cmo \
 ";
 ocamlc.opt;

 stdout = "test_instance_arg.output";
 stderr = "test_instance_arg.output";
 output = "test_instance_arg.output";
 run;

 reference = "test_instance_arg.reference";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/instance_arg/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/instance_arg/test_byte.ml.
   Copies of ../../dunelike/p__.ml, ../../dunelike/p_int.ml, ../../dunelike/p_int.mli, ../../dunelike/p_int__.ml, ../../dunelike/q.mli, ../../dunelike/q__.ml, ../../dunelike/q_impl.ml, ../../dunelike/q_impl__.ml, ../p.mli, lib_q.ml, lib_q.mli, main_instance_arg.ml, test_instance_arg.reference, user.ml, user.mli, user__.ml from testsuite/tests/templates/functorize/instance_arg. *)
