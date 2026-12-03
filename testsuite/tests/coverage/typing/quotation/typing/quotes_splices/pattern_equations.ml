(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/pattern_equations.ml, an expect test. *)

#syntax quotations on

(* Matching on a GADT whose indices are quoted types can add equations on the
   locally abstract types spliced into them. *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
let f (type a) (x : (<[$a]> expr, <[int]> expr) eq) = match x with Refl -> ()
[%%expect.type {|
val f : ('a expr, <[int]> expr) eq -> unit
|}]

let f (type a) (x : (<[int]> expr, <[$a]> expr) eq) = match x with Refl -> ()
[%%expect.type {|
val f : (<[int]> expr, 'a expr) eq -> unit
|}]

let f (type a b) (x : (<[$a]> expr, <[$b]> expr) eq) =
  match x with Refl -> ()
[%%expect.type {|
val f : ('a expr, 'b expr) eq -> unit
|}]

let f (type a) (x : (<[$a * $a]> expr, <[int * string]> expr) eq) =
  match x with Refl -> ()
[%%expect.error {|
File "_", line 1, characters 15-19:
Error: This pattern matches values of type
         (<[$(a) * $(a)]> expr, <[$(a) * $(a)]> expr) eq
       but a pattern was expected which matches values of type
         (<[$(a) * $(a)]> expr, <[int * string]> expr) eq
       Type $(a) is not compatible with type string
|}]


(* Quoted types of different types are incompatible GADT indices. *)

type _ t = A : [`X of <[int]> expr] t | B : [`X of <[string]> expr] t
[%%expect.type {|
type _ t = A : [ `X of <[int]> expr ] t | B : [ `X of <[string]> expr ] t
|}]
let f : [`X of <[int]> expr] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of <[int]> expr ] t -> unit
|}]

type _ t = A : [`X of <[int]> ] t | B : [`X of <[string]> ] t
[%%expect.type {|
type _ t = A : [ `X of <[int]> ] t | B : [ `X of <[string]> ] t
|}]
let f : [`X of <[int]> ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of <[int]> ] t -> unit
|}]

type _ t = A : [`X of int eval ] t | B : [`X of string eval ] t
[%%expect.type {|
type _ t = A : [ `X of int eval ] t | B : [ `X of string eval ] t
|}]
let f : [`X of int eval ] t -> unit = function A -> ()
[%%expect.type {|
val f : [ `X of int eval ] t -> unit
|}]

