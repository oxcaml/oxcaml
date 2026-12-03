(* TEST
 flags = "-i";
 setup-ocamlc.opt-build-env;
 compile_only = "true";
 ocamlc.opt;
 check-ocamlc.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-private/constrained_private_row.ml. *)

(* A private row type whose parameter is constrained to be that row, in a
   signature that the implementation's declaration must be included in.

   CR-someday: with -principal, checking this inclusion doesn't terminate.
   Once that is fixed, check this file with -principal too (e.g. as an expect
   test, which reruns it with -principal; this test compiles it without
   -principal so that it does terminate). *)

module M : sig type 'a v = private [< `A ] as 'a constraint 'a = [< `A ] end
= struct type 'a v = 'a constraint 'a = [< `A ] end
