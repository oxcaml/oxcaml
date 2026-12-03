(* TEST
 readonly_files = "original.ml middle.ml";
 setup-ocamlc.opt-build-env;
 module = "original.ml";
 ocamlc.opt;
 module = "middle.ml";
 ocamlc.opt;
 script = "rm -f original.cmi";
 script;
 flags += " -I ocamlc.opt";
 module = "user_native.ml";
 compile_only = "true";
 ocamlc_opt_exit_status = "0";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* From testsuite/tests/typing-missing-cmi-3/user.ml (expect test): an item of
   it that reaches code that no other test in stage 1 reaches, compiled with
   ocamlc.opt, as oxpect can't run it: linking it needs the implementations of
   other units, which oxpect doesn't link. *)

let x:'a. 'a Middle.t =
  let _r = ref 0 in
  Middle.T
