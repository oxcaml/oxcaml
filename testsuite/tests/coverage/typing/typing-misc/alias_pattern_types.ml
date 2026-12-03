(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/alias_pattern_types.ml, an expect test. *)

(* The type of an alias pattern [p as x] is built from the structure of
   [p], except where [p] keeps the type it was matched against. *)

(* A private record keeps its type. *)
type p = private { a : int }
[%%expect.type {|
type p = private { a : int; }
|}]
let f (r : p) = match r with ({ a = _ } as r') -> r'
[%%expect.type {|
val f : p -> p
|}]


(* A polymorphic field keeps its type. *)
type 'b q = { q : 'a. 'a -> 'a; n : 'b }
[%%expect.type {|
type 'b q = { q : 'a. 'a -> 'a; n : 'b; }
|}]
let f r = match r with ({ q = _; n = 1 } as r') -> r' | r -> r
[%%expect.type {|
val f : int q -> int q
|}]


(* Unboxed tuples and unboxed records are handled as boxed ones. *)
let f x = match x with (#(a, b) as p) -> p
[%%expect.type {|
val f : #('a * 'b) -> #('a * 'b)
|}]


type 'a ur = #{ ua : 'a; ub : int }
[%%expect.type {|
type 'a ur = #{ ua : 'a; ub : int; }
|}]
let f (x : _ ur) = match x with (#{ ua = _; ub = 1 } as p) -> p | _ -> assert false
[%%expect.type {|
val f : 'a ur -> 'a ur
|}]


(* A constructor of a private type keeps its type. *)
type v = private A | B
[%%expect.type {|
type v = private A | B
|}]
let f (x : v) = match x with (A as y) -> y | B -> x
[%%expect.type {|
val f : v -> v
|}]

