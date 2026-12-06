(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "0";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* From testsuite/tests/typing-layouts-products/fat_ptr_typing.ml (expect test):
   an item of it that reaches code that no other test in stage 1 reaches,
   compiled with ocamlopt.opt, as oxpect can't run it: linking it needs C
   functions that the test doesn't provide. *)

(* Typing tests for the [@fat_ptr] attribute on external arguments. *)

(* Valid: a fat pointer (value & bits64) argument, on a [@@noalloc]
   external with a separate native name. *)
external ok : (#(bytes * int64_u)[@fat_ptr]) -> unit = "b" "n" [@@noalloc]
