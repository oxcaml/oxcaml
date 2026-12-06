(* TEST
 flags += " -w -53";
 oxpect;
 flags = "-extension rec_type_parameters";
*)

(* From testsuite/tests/typing-misc/contractive_rec.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(* Recursive types via GADT equations *)

(* Basic GADT equation creating recursive type *)
type ('a, 'b) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type ('a, 'b) eq = Refl : ('a, 'a) eq
|}]

type ('a [@rec]) boxed = Box of 'a
[%%expect.type {|
type ('a [@rec]) boxed = Box of 'a
|}]

(* If [a = a boxed], then [a = a boxed boxed boxed ...] *)
let gadt_recursive (type a) (Refl : (a, a boxed) eq) (x : a) : a boxed = x
[%%expect.type {|
val gadt_recursive : ('a, 'a boxed) eq -> 'a -> 'a boxed
|}]

(* Constrained [@rec] parameters *)

(* [@rec] parameter used in non-contractive constraint should error *)
type ('a [@rec]) bad_constraint = 'b
  constraint 'a = < foo : 'b >
[%%expect.error {|
File "_", line 1, characters 0-30:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be recursive,
       but it is nonrecursive.
|}]
