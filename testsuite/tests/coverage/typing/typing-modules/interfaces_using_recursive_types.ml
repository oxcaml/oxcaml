(* TEST
 readonly_files = "iurt_rec.mli iurt_user.ml";
 flags = "-rectypes";
 setup-ocamlc.opt-build-env;
 module = "iurt_rec.mli";
 ocamlc.opt;
 module = "iurt_user.ml";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/interfaces_using_recursive_types.ml. *)

(* An interface compiled with [-rectypes] can be used by units compiled with
   it too.

   CR-someday: with [type t = 'a -> 'a as 'a] instead, even in a single unit,
   [let f (x : t) : t = x] makes the compiler overflow its stack. *)
