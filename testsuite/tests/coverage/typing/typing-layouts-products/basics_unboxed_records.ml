(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 {
   oxpect;
 }
*)

(* From testsuite/tests/typing-layouts-products/basics_unboxed_records.ml
   (expect test): the items of it that reach code that no other test in stage 1
   reaches, converted to oxpect. *)

;;
#{ i1 = 1 }
[%%expect.error {|
File "_", line 1, characters 3-5:
Error: Unbound unboxed record field i1
|}];;

(* Accessing inner products *)

type t = #{ is: #(int * int) }

let add t =
  let #(x, y) = t.#is in
  x + y

(* Fields can be declared mutable, which affects variance, but can't be
   mutated *)

type accepted = #{ mutable i : int }

let cannot_set (x : accepted) = x.i <- 1
[%%expect.error {|
File "_", line 1, characters 32-40:
Error: The unboxed record field i is declared mutable,
       but fields of unboxed records can't be mutated.
|}]

let cannot_set_inferred x = x.i <- 1
[%%expect.error {|
File "_", line 1, characters 30-31:
Error: Unbound record field i
Hint: There is an unboxed record field with this name.
Only mutable fields of boxed records can be mutated.
|}]

type atomic_bad = #{ mutable a : int [@atomic] }
[%%expect.error {|
File "_", line 1, characters 21-46:
Error: Unboxed record labels cannot be atomic
|}]

type u : immediate
type t = #{ x : float#; y : u }
[%%expect.error {|
File "_", line 1, characters 0-31:
Error: Illegal shadowing of included type t/2 by t/1.
File "_", line 1, characters 0-30:
  Type t/2 came from this include.
File "_", line 1, characters 4-7:
  The value add has no valid type if t/2 is shadowed.
|}]
;;

(* We don't yet have syntax for setting an unboxed record field.
   However, the below, using a boxed set field, will never work. *)

type immutable_unboxed = #{ i : int }

let cannot_set (x : immutable_unboxed) = x.i <- 2
[%%expect.error {|
File "_", line 1, characters 41-49:
Error: The unboxed record field i is not mutable
Hint: Only mutable fields of boxed records can be mutated.
|}]
