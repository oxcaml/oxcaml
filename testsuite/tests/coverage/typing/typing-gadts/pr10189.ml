(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/pr10189.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct
  type e
  type 'a d
  type i = <m : 'c. 'c -> 'c d >
  type j = <m : 'c. 'c -> e >
end
[%%expect.type {|
module M :
  sig
    type e
    type 'a d
    type i = < m : 'c. 'c -> 'c d >
    type j = < m : 'c. 'c -> e >
  end
|}]
type _ t = A : M.i t
[%%expect.type {|
type _ t = A : M.i t
|}]
let g (y : M.j t option) =
  let None = y in ()
[%%expect.warn {|
File "_", line 1, characters 2-20:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: Some A
|}]
[%%expect.type {|
val g : M.j t option -> unit
|}]


module rec M: sig
  type x
  type 'a t = A constraint 'a = <x: 'a. 'a -> x >
end = struct
  type x
  type 'a t = A constraint 'a = <x:'a. 'a -> 'a >
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type x = M.x
           type 'b t = 'b M.t = A constraint 'b = < x : 'a. 'a -> 'a >
         end
       is not included in
         sig type x type 'b t = A constraint 'b = < x : 'a. 'a -> x > end
       Type declarations do not match:
         type 'b t = 'b M.t = A constraint 'b = < x : 'a. 'a -> 'a >
       is not included in
         type 'b t = A constraint 'b = < x : 'a. 'a -> x >
       Their parameters differ:
       The type < x : 'a. 'a -> 'a > is not equal to the type
         < x : 'a. 'a -> x >
       Type 'a is not equal to type x = M.x
       The method x has type 'a. 'a -> 'a, but the expected method type was
       'a. 'a -> x
       File "<phrase_3>", line 2, characters 2-49: Expected declaration
       File "<phrase_3>", line 5, characters 2-49: Actual declaration
|}]

