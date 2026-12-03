(* TEST
 (* [Unmentionable] transitive deps of a [-functorize] bundle, in the
    dune-library-style layout of [../dunelike]: only the wrapper [Foo] is
    passed to [-functorize]; [Foo__], [Foo__A], [Foo__B] and [Foo__C] are
    pulled in transitively and bundled as [Unmentionable].  Only [Foo] can
    be named through the instance.  Naming a dep, whether by a dotted path
    ([main_dep_via_dot.ml]), after [open]ing the instance
    ([main_open_dep.ml], [main_open_inst.ml]), by [open]ing the dep itself
    ([main_open_dep_directly.ml]) or by ascribing a signature that exports
    it ([main_ascribe_dep.ml]), fails to compile. *)

 readonly_files = "\
   main_dep_via_dot.ml bad_dep_via_dot.reference \
   main_open_dep.ml bad_open_dep.reference \
   main_open_inst.ml bad_open_inst.reference \
   main_open_dep_directly.ml bad_open_dep_directly.reference \
   main_ascribe_dep.ml bad_ascribe_dep.reference \
 ";

 setup-ocamlc.opt-build-env;

 set OCAMLPARAM = "";

 script = "mkdir p p_int foo bundle_foo_lib";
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

 src = "${test_source_directory}/foo__.ml \
        ${test_source_directory}/a.ml \
        ${test_source_directory}/b.ml \
        ${test_source_directory}/c.ml \
        ${test_source_directory}/foo.ml";
 dst = "foo/";
 copy;

 set flg_base = "-w -53";
 set flg = "$flg_base -no-alias-deps -nocwd";
 set flg_int_iface = "$flg -w -49";

 (* Parameter [P] and argument [P_int]. *)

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

 (* Library [Foo]: renaming module [Foo__], [Foo__A]/[Foo__B]/[Foo__C] and
    the wrapper. *)

 flags = "$flg_int_iface -parameter P -I p";
 module = "foo/foo__.ml";
 ocamlc.opt;

 set flg_lib = "$flg -parameter P -I p -H foo -open-cmi foo/foo__.cmi";

 flags = "$flg_lib -o foo/foo__A.cmo";
 module = "foo/a.ml";
 ocamlc.opt;

 flags = "$flg_lib -o foo/foo__B.cmo";
 module = "foo/b.ml";
 ocamlc.opt;

 flags = "$flg_lib -o foo/foo__C.cmo";
 module = "foo/c.ml";
 ocamlc.opt;

 flags = "$flg_lib";
 module = "foo/foo.ml";
 ocamlc.opt;

 (* Bundle only [Foo]; the [Foo__*] modules are pulled in transitively. *)

 flags = "$flg -functorize -I p -I foo Foo";
 module = "";
 program = "bundle_foo_lib/bundle_foo_lib.cmo";
 all_modules = "";
 ocamlc.opt;

 set flg_main = "$flg -I bundle_foo_lib -I p -I p_int -I foo";

 (* Naming a dep via a dotted path. *)

 flags = "$flg_main";
 module = "main_dep_via_dot.ml";
 ocamlc_opt_exit_status = "2";
 compiler_output2 = "bad_dep_via_dot.output";
 ocamlc.opt;

 compiler_reference2 = "bad_dep_via_dot.reference";
 check-ocamlc.opt-output;

 (* Naming a dep after [open]ing the instance: opening a functor
    application goes through [Env.add_signature], which must preserve
    visibility. *)

 flags = "$flg_main";
 module = "main_open_dep.ml";
 ocamlc_opt_exit_status = "2";
 compiler_output2 = "bad_open_dep.output";
 ocamlc.opt;

 compiler_reference2 = "bad_open_dep.reference";
 check-ocamlc.opt-output;

 (* Naming a dep after [open]ing a named instance: opening a module path
    goes through [Env.add_components] instead, which must preserve
    visibility as well. *)

 flags = "$flg_main";
 module = "main_open_inst.ml";
 ocamlc_opt_exit_status = "2";
 compiler_output2 = "bad_open_inst.output";
 ocamlc.opt;

 compiler_reference2 = "bad_open_inst.reference";
 check-ocamlc.opt-output;

 (* [open]ing a dep directly is rejected like any other mention of it. *)

 flags = "$flg_main";
 module = "main_open_dep_directly.ml";
 ocamlc_opt_exit_status = "2";
 compiler_output2 = "bad_open_dep_directly.output";
 ocamlc.opt;

 compiler_reference2 = "bad_open_dep_directly.reference";
 check-ocamlc.opt-output;

 (* Ascribing a signature that exports a dep is rejected by [Includemod]. *)

 flags = "$flg_main";
 module = "main_ascribe_dep.ml";
 ocamlc_opt_exit_status = "2";
 compiler_output2 = "bad_ascribe_dep.output";
 ocamlc.opt;

 compiler_reference2 = "bad_ascribe_dep.reference";
 check-ocamlc.opt-output;
*)

(* From testsuite/tests/templates/functorize/unmentionable/test_byte.ml,
   compiled with ocamlc.opt rather than ocamlc.byte, so that the compiler
   records its coverage. Copies of a.ml, b.ml, bad_ascribe_dep.reference,
   bad_dep_via_dot.reference, bad_open_dep.reference,
   bad_open_dep_directly.reference, bad_open_inst.reference, c.ml, foo.ml,
   foo__.ml, main_ascribe_dep.ml, main_dep_via_dot.ml, main_open_dep.ml,
   main_open_dep_directly.ml, main_open_inst.ml, p.mli, p__.ml, p_int.ml,
   p_int.mli, p_int__.ml from there and its parent directories. *)
