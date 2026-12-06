(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-gadts/counterexample_wildcards.ml, an expect test. *)

(* When checking exhaustiveness, wildcards of a missing case are expanded
   into the constructors of their type, if these are all GADT
   constructors, or into nothing for an empty type. *)

type empty = |
[%%expect.type {|
type empty = |
|}]
type t = A of empty | B of empty | C
[%%expect.type {|
type t = A of empty | B of empty | C
|}]
let f = function C -> ()
[%%expect.type {|
val f : t -> unit
|}]


type _ g = G1 : int g | G2 : bool g
[%%expect.type {|
type _ g = G1 : int g | G2 : bool g
|}]
type u = D of int g | E of int g | F
[%%expect.type {|
type u = D of int g | E of int g | F
|}]
let g = function F -> ()
[%%expect.warn {|
File "_", line 1, characters 8-24:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: D G1
|}]
[%%expect.type {|
val g : u -> unit
|}]

