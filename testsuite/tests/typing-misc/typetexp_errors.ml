(* TEST
 oxpect;
*)

type ('a,'at,'any,'en) t = A of 'an
[%%expect.error {|
File "_", line 1, characters 32-35:
Error: The type variable 'an is unbound in this type declaration.
Hint:       Did you mean 'a, 'any, 'at or 'en?
|}]
[%%expect.type {|
|}]

type mismatched = [< `A of int | `B of float > `B `C]
[%%expect.error {|
File "_", line 1, characters 18-53:
Error: The constructor `C is missing from the upper bound (between < and >)
       of this polymorphic variant but is present in
       its lower bound (after >).
Hint: Either add `C in the upper bound, or remove it from the lower bound.
|}]
[%%expect.type {|
|}]

type ('_a) underscored = A of '_a
[%%expect.error {|
File "_", line 1, characters 6-9:
Error: The type variable name '_a is not allowed in programs
|}]
[%%expect.type {|
|}]

type underscored_bis = (int -> int as '_a)
[%%expect.error {|
File "_", line 1, characters 39-41:
Error: The type variable name '_a is not allowed in programs
|}]
[%%expect.type {|
|}]

(* The next two hit the unification error case at the end of
   Typetexp.globalize_used_variables. *)
let f (x: int as 'a) (y: float as 'a) = (x,y)
[%%expect.error {|
File "_", line 1, characters 25-36:
Error: This type float should be an instance of type int
|}]
[%%expect.type {|
|}]

type 'a t1 = 'a constraint 'a = 'b list
type 'a t2 = 'a constraint 'a = 'b option

let f (x : 'a t1) = (assert false : 'a t2)
[%%expect.error {|
File "_", line 1, characters 36-38:
Error: This type 'a option should be an instance of type 'b list
|}]
[%%expect.type {|
|}]
