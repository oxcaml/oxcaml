(* TEST
 (* test.ml, with ocamlc.opt rather than ocamlc.byte: the native-code
    compiler records the coverage of the type checker. *)
(* This tests the -H flag.

   The basic structure is that libc depends on libb, which depends on liba.  We
   want to test a few things:

   - Compiling libc with -I liba allows the compiler to see the type definitions
     in liba and allows c.ml to reference it directly.

   - Compiling libc with -H liba allows the compiler to see the type definitions
     in liba, but doesn't allow c.ml to reference it directly.

   - If -H and -I are are passed for two different versions of liba, the -I one
     takes priority.

   - If -H is passed twice with two different versions of liba, the first takes
     priority.

   The liba_alt directory has an alternate versions of liba used for testing the
   precedence order of the includes.
*)

subdirectories = "liba liba_alt libb libc";
setup-ocamlc.opt-build-env;

flags = "-I liba -nocwd";
module = "liba/a.ml";
ocamlc.opt;

flags = "-I liba_alt -nocwd";
module = "liba_alt/a.ml";
ocamlc.opt;

flags = "-I liba -I libb -nocwd";
module = "libb/b.ml";
ocamlc.opt;

flags = "-nocwd";
module = "libb/with_sub.ml";
ocamlc.opt;
{
  (* Test hiding A completely. You can't do much with types from it because
     their layouts are unknown. *)
  flags = "-I libb -nocwd";
  module = "libc/c2.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/missing_cmi_layout.ocamlc.reference";
  check-ocamlc.opt-output;
}
{
  (* Test hiding A completely, but using it *)
  flags = "-I libb -nocwd";
  module = "libc/c1.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 = "${test_source_directory}/not_included.ocamlc.reference";
  check-ocamlc.opt-output;
}
(* Test transitive use of A's cmi, both with -I and with -H. *)
{
  split [
  | flags = "-I liba -I libb -nocwd";
  | flags = "-H liba -I libb -nocwd";
  ]
  module = "libc/c1.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}
{
  (* Test direct use of A cmi with -H. *)
  flags = "-H liba -I libb -nocwd";
  module = "libc/c3.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/cant_reference_hidden.ocamlc.reference";
  check-ocamlc.opt-output;
}

(* The next four tests check that -I takes priority over -H regardless of the
   order on the command line.
*)
{
  split [
  | flags = "-H liba_alt -I liba -I libb -nocwd";
  | flags = "-I liba -H liba_alt -I libb -nocwd";
  ]
  module = "libc/c1.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}
{
  not-target-windows;
  split [
  | flags = "-H liba -I liba_alt -I libb -nocwd";
  | flags = "-I liba_alt -H liba -I libb -nocwd";
  ]
  module = "libc/c1.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/wrong_include_order.ocamlc.reference";
  check-ocamlc.opt-output;
}

(* The next two tests show that earlier -Hs take priority over later -Hs *)
{
  not-target-windows;
  flags = "-H liba_alt -H liba -I libb -nocwd";
  module = "libc/c1.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/wrong_include_order.ocamlc.reference";
  check-ocamlc.opt-output;
}
{
  flags = "-H liba -H liba_alt -I libb -nocwd";
  module = "libc/c1.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}

(* Test that a hidden `A` doesn't become visible as a result of the typechecker
   using it. *)
{
  flags = "-H liba -I libb -nocwd";
  module = "libc/c4.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/hidden_stays_hidden.ocamlc.reference";
  check-ocamlc.opt-output;
}

(* Test that a hidden `A` doesn't become visible to -no-alias-deps checking
   just because the typechecker loaded it earlier. *)
{
  flags = "-H liba -I libb -no-alias-deps -nocwd";
  module = "libc/c6.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/alias_after_hidden_load.ocamlc.reference";
  check-ocamlc.opt-output;
}

(* Test that type-directed constructor disambiguation works through -H (at
   least, for now). *)
{
  flags = "-H liba -I libb -nocwd";
  module = "libc/c5.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}

(* Test that [-open-cmi] reads the cmi from the given path without
   consulting the include path, and that it works alongside -H. *)
{
  split [
  | flags = "-nocwd -open-cmi liba/a.cmi";
  | flags = "-H liba -I libb -nocwd -open-cmi liba/a.cmi";
  ]
  module = "libb/b_open.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}

(* Test that [-open-cmi] of a hidden module does not make user-code
   references to that module legal. *)
{
  flags = "-H liba -I libb -nocwd -open-cmi liba/a.cmi";
  module = "libc/c3.ml";
  setup-ocamlc.opt-build-env;
  ocamlc_opt_exit_status = "2";
  ocamlc.opt;
  compiler_reference2 =
    "${test_source_directory}/cant_reference_hidden.ocamlc.reference";
  check-ocamlc.opt-output;
}

(* Test that an [-open] following an earlier [-open-cmi] can refer to a
   module brought into scope by it: command-line order is preserved. *)
{
  flags = "-nocwd -open-cmi libb/with_sub.cmi -open A";
  module = "libb/uses_float.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}

(* Test that [-open-cmi] loads the cmi at the given path and ignores any
   in-scope module of the same name: the sub-module [A] brought into scope
   by [-open-cmi libb/with_sub.cmi] does not shadow the subsequent
   [-open-cmi liba/a.cmi]. *)
{
  flags = "-nocwd -open-cmi libb/with_sub.cmi -open-cmi liba/a.cmi";
  module = "libb/uses_int.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}

(* Test that a trailing [-open-cmi] overrides an earlier [-open]:
   command-line order is preserved across the two flag kinds. *)
{
  flags = "-I liba -nocwd -open A -open-cmi libb/with_sub.cmi";
  module = "libb/uses_string.ml";
  setup-ocamlc.opt-build-env;
  ocamlc.opt;
}

*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/hidden_includes/test_ocamlc_opt.ml.
   Derived from testsuite/tests/hidden_includes/test.ml.
   Copies of liba/, liba_alt/, libb/, libc/ from testsuite/tests/hidden_includes. *)
