(* TEST
 readonly_files = "intrinsics.ml";
 setup-ocamlopt.opt-build-env;
 all_modules = "intrinsics.ml";
 compile_only = "true";
 ocamlopt.opt;

 flags = " -O3 -I ocamlopt.opt";
 flags += " -experimental-optimizations";
 flags += " -g -gdwarf-inlined-frames";
 oxpect;
*)

(* From testsuite/tests/codegen/builtins.ml (expect test): its set-up, which
   compiles intrinsics.ml with ocamlopt.opt, reaches code that no other test in
   stage 1 reaches; only its first item is kept, converted to oxpect. *)

open Intrinsics
[%%expect.type {|

|}]
