(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/abstract_kind_bounds_ikinds.ml, an expect test. *)

(* A type of an abstract kind may stand for a type of any kind, so it bounds
   nothing: a record containing it is not immutable data. *)

kind_ k
type t : k
[%%expect.type {|
type t : k
|}]


type r : immutable_data = { x : t }
[%%expect.error {|
File "_", line 1, characters 0-35:
Error: This type definition does not satisfy its kind annotation
         immutable_data,
       because t is not mod forkable unyielding many stateless immutable.
|}]

