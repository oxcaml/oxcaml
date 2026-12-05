(* TEST (* DO NOT EDIT. Instead edit functorize/dunelike/test_byte.ml and run gen-ocamlc-opt.sh. *)
 (* Dune-library-style layout: [a.ml]/[b.ml]/[c.ml] are compiled to
    [Foo__A]/[Foo__B]/[Foo__C] via [-o]; renaming module [foo__]
    aliases them; wrapper [foo.ml] re-exposes only [B] via [include B].

    Bundling just [Foo] pulls in all of [Foo__A]/[Foo__B]/[Foo__C]
    transitively: every module referenced from a loaded cmi's
    bound_globals is loaded and bundled, including ones only recorded
    as pure aliases under -no-alias-deps (e.g. [Foo__C], referenced
    only by [foo__.cmi]). *)

 readonly_files = "\
   foo__.ml a.ml b.ml c.ml foo.ml \
   main_foo_lib.ml test_functorize_foo_lib.reference \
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

 src = "foo__.ml a.ml b.ml c.ml foo.ml";
 dst = "foo/";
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

 (* Renaming module [Foo__]. *)

 flags = "$flg_int_iface -parameter P -I p";
 module = "foo/foo__.ml";
 ocamlc.opt;

 set flg_lib = "$flg -parameter P -I p -H foo -open-cmi foo/foo__.cmi";

 (* [a.ml] compiled as [Foo__A]. *)

 flags = "$flg_lib -o foo/foo__A.cmo";
 module = "foo/a.ml";
 ocamlc.opt;

 (* [b.ml] compiled as [Foo__B].  Uses [A] via the [Foo__] alias. *)

 flags = "$flg_lib -o foo/foo__B.cmo";
 module = "foo/b.ml";
 ocamlc.opt;

 (* [c.ml] compiled as [Foo__C].  Uses both [A] and [B]; not referenced
    by the wrapper [Foo]. *)

 flags = "$flg_lib -o foo/foo__C.cmo";
 module = "foo/c.ml";
 ocamlc.opt;

 (* Wrapper [Foo] — body-level uses of [A] and [B] force [Exact] deps. *)

 flags = "$flg_lib";
 module = "foo/foo.ml";
 ocamlc.opt;

 (* Bundle only [Foo].  [Foo__A], [Foo__B] and [Foo__C] get pulled in
    transitively via the loaded cmis' bound_globals. *)

 flags = "$flg -functorize -I p -I foo Foo";
 module = "";
 program = "bundle_foo_lib/bundle_foo_lib.cmo";
 all_modules = "";
 ocamlc.opt;

 flags = "$flg -I bundle_foo_lib -I p -I p_int -I foo";
 module = "main_foo_lib.ml";
 ocamlc.opt;

 flags = "$flg_link";
 module = "";
 program = "$test_build_directory/test_functorize_foo_lib.bc";
 all_modules = "\
   foo/foo__.cmo \
   foo/foo__A.cmo \
   foo/foo__B.cmo \
   foo/foo__C.cmo \
   foo/foo.cmo \
   p_int/p_int__.cmo \
   p_int/p_int.cmo \
   bundle_foo_lib/bundle_foo_lib.cmo \
   main_foo_lib.cmo \
 ";
 ocamlc.opt;

 stdout = "test_functorize_foo_lib.output";
 stderr = "test_functorize_foo_lib.output";
 output = "test_functorize_foo_lib.output";
 run;

 reference = "test_functorize_foo_lib.reference";
 check-program-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/templates/functorize/dunelike/test_ocamlc_opt.ml.
   Derived from testsuite/tests/templates/functorize/dunelike/test_byte.ml.
   Copies of ../../dunelike/p__.ml, ../../dunelike/p_int.ml, ../../dunelike/p_int.mli, ../../dunelike/p_int__.ml, ../p.mli, a.ml, b.ml, c.ml, foo.ml, foo__.ml, main_foo_lib.ml, test_functorize_foo_lib.reference from testsuite/tests/templates/functorize/dunelike. *)
