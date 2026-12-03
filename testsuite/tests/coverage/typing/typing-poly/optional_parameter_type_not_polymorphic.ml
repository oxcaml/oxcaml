(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/optional_parameter_type_not_polymorphic.ml, an expect test. *)

(* The type of an optional parameter can't be polymorphic. *)

type t = ?x:('a. 'a) -> unit
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: Optional parameters cannot be polymorphic
|}]

