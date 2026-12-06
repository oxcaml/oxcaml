(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/polymorphic_variant_type_errors.ml, an expect test. *)

(* Errors in polymorphic variant types. *)

(* Distinct tags must have distinct hashes. *)
type t = [ `Eric_Cooper | `azdwbie ]
[%%expect.error {|
File "_", line 1, characters 9-36:
Error: Variant tags `azdwbie and `Eric_Cooper have the same hash value.
       Change one of them.
|}]


(* A tag can't have two different argument types. *)
type t = [ `A of int | `A of string ]
[%%expect.error {|
File "_", line 1, characters 9-37:
Error: This variant type contains a constructor [ `A of string ]
       which should be [ `A of int ]
|}]


(* A tag that is surely present can't have a conjunctive type. *)
type t = [ `A of int & string ]
[%%expect.error {|
File "_", line 1, characters 9-31:
Error: The present constructor A has a conjunctive type
|}]


(* Only polymorphic variant types can be included... *)
type t = [ `A | int ]
[%%expect.error {|
File "_", line 1, characters 16-19:
Error: The type int does not expand to a polymorphic variant type
|}]


(* ...once they are defined. *)
type t = [ `A | u ] and u = [ `B ]
[%%expect.error {|
File "_", line 1, characters 16-17:
Error: The type constructor u is not yet completely defined
|}]


(* The same holds for the tags of a pattern and its expected type. *)
let f : [`Eric_Cooper] -> int = function (x : [`azdwbie]) -> 1
[%%expect.error {|
File "_", line 1, characters 41-57:
Error: Variant tags `Eric_Cooper and `azdwbie have the same hash value.
       Change one of them.
|}]


(* A tag with an argument matched by a pattern can be made absent by a later
   constraint; this is reported once typing is done. *)
let f x = ignore (match x with `A | `B 1 -> 1); ignore (x : [`A])
[%%expect.error {|
File "_", line 1, characters 36-40:
Error: This pattern matches values of type [? `B of int ]
       but a pattern was expected which matches values of type [ `A ]
       The second variant type does not allow tag(s) `B
|}]
[%%expect.warn {|
File "_", line 1, characters 17-46:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: `B 0
|}]

