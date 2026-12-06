(* TEST
 flags = "-extension-universe alpha";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/counter_examples.ml, an expect test. *)

(* Which counter-example a non-exhaustive match reports. *)

(* For floats, the first of 0, 1, 2... that is not matched. *)
let f = function 0.0 -> 0 | 1.0 -> 1
[%%expect.warn {|
File "_", line 1, characters 8-36:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 2.
|}]
[%%expect.type {|
val f : float -> int @@ stateless
|}]


let f = function #0.0 -> 0 | #1.0 -> 1
[%%expect.warn {|
File "_", line 1, characters 8-38:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #2.
|}]
[%%expect.type {|
val f : float# -> int @@ stateless
|}]


(* For polymorphic variants of a closed type, all the missing tags, with an
   argument when they have one. *)
let f (x : [`A | `B | `C]) = match x with `A -> 0
[%%expect.warn {|
File "_", line 1, characters 29-49:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (`B|`C)
|}]
[%%expect.type {|
val f : [ `A | `B | `C ] -> int @@ stateless
|}]


let f (x : [`A | `B of int | `C]) = match x with `A -> 0
[%%expect.warn {|
File "_", line 1, characters 36-56:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (`B _|`C)
|}]
[%%expect.type {|
val f : [ `A | `B of int | `C ] -> int @@ stateless
|}]


(* For arrays, the shortest length not matched. *)
let f = function [| |] -> 0 | [| _ |] -> 1 | [| _; _ |] -> 2
[%%expect.warn {|
File "_", line 1, characters 8-60:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: [| _ ; _ ; _ |]
|}]
[%%expect.type {|
val f : 'a array -> int @@ stateless
|}]


(* A record or unboxed record with a field of an empty type is empty: the
   counter-example [Some _] is refuted, so these matches are exhaustive. *)
type _ g = I : int g | S : string g
[%%expect.type {|
type _ g = I : int g | S : string g
|}]
type r = { r : char g }
[%%expect.type {|
type r = { r : char g; }
|}]
type ur = #{ ur : char g }
[%%expect.type {|
type ur = #{ ur : char g; }
|}]
let f (x : r option) = match x with None -> 0
[%%expect.type {|
val f : r option -> int @@ stateless
|}]


let f (x : ur) = match x with _ -> .
[%%expect.type {|
val f : ur -> 'a @@ stateless
|}]


(* When all the clauses are guarded, the match is not exhaustive, but with
   warning 8 disabled, that's not reported. *)
let f x = (match x with _ when x > 0 -> 1) [@warning "-8"]
[%%expect.type {|
val f : int -> int
|}]

