(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/value_inclusion_shared_types.ml, an expect test. *)

(* A weak type variable of the implementation can be instantiated to a type of
   the signature, also when that type is shared between several places. *)

module M : sig val x : ((int list as 'b) * 'b) list ref end =
  struct let x = ref [] end
[%%expect.type {|
module M : sig val x : (int list * int list) list ref end
|}]

