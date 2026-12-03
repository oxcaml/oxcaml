(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-or-null/mod_bounds_nullability.ml, an expect test. *)

(* Several nullability bounds in a kind annotation combine to the least of
   them, whichever order they are written in. *)

type t1 : value_or_null mod non_null maybe_null
[%%expect.type {|
type t1 : value_maybe_separable
|}]
type t2 : value_or_null mod maybe_null non_null
[%%expect.type {|
type t2 : value_maybe_separable
|}]
type t3 : value_or_null mod maybe_null
[%%expect.type {|
type t3 : value_or_null
|}]


type u1 = t1 or_null
[%%expect.type {|
type u1 = t1 or_null
|}]
type u2 = t2 or_null
[%%expect.type {|
type u2 = t2 or_null
|}]


type u3 = t3 or_null
[%%expect.error {|
File "_", line 1, characters 10-12:
Error: This type t3 should be an instance of type
         ('a : value_maybe_separable)
       The layout of t3 is value_or_null
         because of the definition of t3 at file "<phrase_2>", line 1, characters 0-38.
       But the layout of t3 must be a sublayout of value_maybe_separable
         because the type argument of or_null has layout value.
|}]


type t : value mod foo
[%%expect.error {|
File "_", line 1, characters 19-22:
Error: Unrecognized modifier foo.
|}]

