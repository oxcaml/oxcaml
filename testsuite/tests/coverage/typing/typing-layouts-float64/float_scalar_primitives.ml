(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-float64/float_scalar_primitives.ml, an expect test. *)

(* The float scalar primitives ([%float#_neg], [%float#_add],
   [%float#_compare], ...) fix the layouts of their arguments and results: the
   naked float ones take and return [float64], except that comparisons return a
   tagged [int], and the boxed ones take and return [value]. *)

external neg : float# -> float# = "%float#_neg"
[%%expect.type {|
external neg : float# -> float# = "%float#_neg"
|}]
external neg_boxed : float -> float = "%float_neg"
[%%expect.type {|
external neg_boxed : float -> float = "%float_neg"
|}]
external add : float# -> float# -> float# = "%float#_add"
[%%expect.type {|
external add : float# -> float# -> float# = "%float#_add"
|}]
external compare : float# -> float# -> int = "%float#_compare"
[%%expect.type {|
external compare : float# -> float# -> int = "%float#_compare"
|}]


external bad_neg : float -> float# = "%float#_neg"
[%%expect.error {|
File "_", line 1, characters 19-34:
Error: The primitive [%float#_neg] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]


external bad_add : float# -> float -> float# = "%float#_add"
[%%expect.error {|
File "_", line 1, characters 19-44:
Error: The primitive [%float#_add] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]


external bad_compare : float# -> float# -> int# = "%float#_compare"
[%%expect.error {|
File "_", line 1, characters 23-47:
Error: The primitive [%float#_compare] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

