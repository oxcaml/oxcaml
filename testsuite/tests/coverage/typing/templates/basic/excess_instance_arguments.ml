(* TEST
 readonly_files = "\
   xa_p.mli xa_q.mli xa_p_int.ml xa_q_int.ml xa_mid.ml xa_clk.ml \
   xa_user.ml xa_short_paths.ml xa_main.ml \
   excess_instance_arguments.reference \
   excess_instance_arguments.short_paths.reference \
 ";
 setup-ocamlc.opt-build-env;
 (* warning 49: no cmi file for the alias in [xa_mid.ml].
    warning 53: misplaced attribute [@jane.non_erasable.instances]. *)
 set flg = "-no-alias-deps -w -49-53";
 flags = "$flg -as-parameter";
 module = "xa_p.mli xa_q.mli";
 ocamlc.opt;
 flags = "$flg -as-argument-for Xa_p";
 module = "xa_p_int.ml";
 ocamlc.opt;
 flags = "$flg -as-argument-for Xa_q";
 module = "xa_q_int.ml";
 ocamlc.opt;
 flags = "$flg -parameter Xa_p -parameter Xa_q";
 module = "xa_mid.ml";
 ocamlc.opt;
 flags = "$flg -parameter Xa_q";
 module = "xa_clk.ml xa_user.ml";
 ocamlc.opt;
 {
   flags = "$flg -parameter Xa_q -short-paths";
   module = "xa_short_paths.ml";
   compiler_output2 = "excess_instance_arguments.short_paths.output";
   ocamlc_opt_exit_status = "2";
   ocamlc.opt;
   compiler_reference2 = "excess_instance_arguments.short_paths.reference";
   check-ocamlc.opt-output;
 }{
   module = "";
   flags = "-instantiate";
   program = "xa_clk-Xa_q_int.cmo";
   all_modules = "xa_clk.cmo xa_q_int.cmo";
   ocamlc.opt;
   program = "xa_mid-Xa_p_int-Xa_q_int.cmo";
   all_modules = "xa_mid.cmo xa_p_int.cmo xa_q_int.cmo";
   ocamlc.opt;
   program = "xa_user-Xa_q_int.cmo";
   all_modules = "xa_user.cmo xa_q_int.cmo";
   ocamlc.opt;

   flags = "$flg";
   module = "xa_main.ml";
   ocamlc.opt;

   flags = "";
   program = "${test_build_directory}/excess_instance_arguments.bc";
   module = "";
   all_modules = "\
     xa_p_int.cmo xa_q_int.cmo \
     xa_clk.cmo xa_clk-Xa_q_int.cmo \
     xa_mid.cmo xa_mid-Xa_p_int-Xa_q_int.cmo \
     xa_user.cmo xa_user-Xa_q_int.cmo \
     xa_main.cmo \
   ";
   ocamlc.opt;

   output = "excess_instance_arguments.output";
   exit_status = "0";
   run;

   reference = "excess_instance_arguments.reference";
   check-program-output;
 }
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/basic/excess_instance_arguments.ml. *)

(* A module can be reached under a name with arguments it doesn't take:
   [Xa_mid(Xa_p)(Xa_p_int).C] is [Xa_clk[Xa_p:Xa_p_int]], which is [Xa_clk]
   (see [xa_mid.ml] and [xa_user.ml]). In [xa_user.ml], which takes [Xa_q]
   like [Xa_clk], both names are the same runtime parameter, which the
   instance [Xa_user[Xa_q:Xa_q_int]] gets as [Xa_clk[Xa_q:Xa_q_int]]. With
   [-short-paths], the type [Xa_clk.t] is printed with the module's own
   name, not the other one. *)
