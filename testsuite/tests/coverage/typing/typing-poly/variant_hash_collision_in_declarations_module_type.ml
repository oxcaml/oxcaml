(* TEST
 flags = "";
 setup-ocamlopt.opt-build-env;
 compile_only = "true";
 ocamlopt_opt_exit_status = "2";
 ocamlopt.opt;
 check-ocamlopt.opt-output;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/variant_hash_collision_in_declarations.ml, an expect test. *)

(* [`azdwbie] and [`c7diagq] have the same hash value. A collision found while
   unifying the types in a declaration, rather than in an expression, is
   reported against the whole program. *)

(* CR-someday: these errors have no location. *)

(* Compiled with ocamlopt.opt rather than oxpect: the error has no location in an item, so oxpect can't record it. *)

module type S = sig type 'a t constraint 'a = [> `azdwbie ] end
module type T = S with type 'a t = 'a constraint 'a = [> `c7diagq ]
