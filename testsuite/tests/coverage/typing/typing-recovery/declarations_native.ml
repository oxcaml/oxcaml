(* TEST
 flags = " -typing-recovery";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-recovery/declarations_native.ml. *)

(* The errors in declarations of types, classes and modules are recovered from
   by ocamlopt.opt, and all of them are reported. *)

type ('a, 'a) t = 'a

class c = object method m = 1 method m = 2 end

module M = Unknown

module type S = sig type u = Unknown.t end

let x : string = 1
