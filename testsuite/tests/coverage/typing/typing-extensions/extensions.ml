(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-extensions/extensions.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* The type must be open to create extension *)
type foo
;;

type foo += A of int
[%%expect.error {|
File "_", line 1, characters 0-20:
Error: Type definition foo is not extensible
|}]
;;

(* The type must be public to create extension *)
type foo = private ..
;;

type foo += A of int
[%%expect.error {|
File "_", line 1, characters 12-20:
Error: Cannot extend private type definition foo
|}]
;;

(* Signatures can make an extension private *)
type foo = ..
;;

module M = struct type foo += A of int end
;;

module type S = sig type foo += private A of int end
;;

module M_S = (M : S)
;;

let a2 = M_S.A 20
[%%expect.error {|
File "_", line 1, characters 9-17:
Error: Cannot use private constructor A to create values of type foo
|}]
;;

(* Signatures must respect the type of the constructor *)
type ('a, 'b) bar = ..

module M : sig
  type ('a, 'b) bar += A of 'a
end = struct
  type ('a, 'b) bar += A of 'b
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) bar += A of 'b end
       is not included in
         sig type ('a, 'b) bar += A of 'a end
       Extension declarations do not match:
         type ('a, 'b) bar += A of 'b
       is not included in
         type ('a, 'b) bar += A of 'a
       Constructors do not match:
         A of 'b
       is not the same as:
         A of 'a
       The type 'b is not equal to the type 'a
       File "<phrase_10>", line 1, characters 23-30: Expected declaration
       File "<phrase_10>", line 3, characters 23-30: Actual declaration
|}]

module M = struct type foo += private B1 of int end
;;

type foo += private B2 = M.B1
;;

type foo += B3 = M.B1
[%%expect.error {|
File "_", line 1, characters 17-21:
Error: The constructor M.B1 is private
|}]
;;

(* Extensions can be rebound even if type is private *)
module M : sig type foo = private .. type foo += A1 of int end
  = struct type foo = .. type foo += A1 of int end

type M.foo += A2 = M.A1

(* Rebinding handles abbreviations *)
type 'a foo = ..
[%%expect.error {|
File "_", line 1, characters 0-16:
Error: Illegal shadowing of included type foo/2 by foo/3.
File "_", line 1, characters 0-13:
  Type foo/2 came from this include.
File "_", line 1, characters 0-52:
  The module type S has no valid type if foo/2 is shadowed.
|}]
;;

type 'a foo1 = 'a foo = ..
;;

type 'a foo2 = 'a foo = ..
;;

type 'a foo1 +=
    A of int
  | B of 'a
  | C : int foo1
;;

type 'a foo2 +=
    D = A
  | E = B
  | F = C
;;

(* Extensions must obey variances *)
type +'a foo = ..
;;

type _ foo += C : ('a -> int) -> 'a foo
[%%expect.error {|
File "_", line 1, characters 0-39:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
;;

type 'a bar = ..
;;

type +'a bar += D of (int -> 'a)
[%%expect.error {|
File "_", line 1, characters 0-32:
Error: This extension does not match the definition of type bar
       Their variances do not agree.
|}]
;;

type -'a poly_and_contravariant = .. constraint <x: 'a. 'a -> 'a; ..> = 'a
type 'a poly_and_contravariant += A | X of 'a
[%%expect.error {|
File "_", line 1, characters 0-45:
Error: In the extension constructor
         type 'a poly_and_contravariant += X of 'a
       the type variable 'a has a variance that
       is not reflected by its occurrence in type parameters.
       It was expected to be contravariant, but it is covariant.
|}]

exception Foo of int * int option
;;

exception Bar of int option
;;

let x = Foo(3, Some 4), Bar(Some 5)
;;

type foo += Foo of string
[%%expect.error {|
File "_", line 1, characters 0-25:
Error: This extension does not match the definition of type foo
       They have different arities.
|}]
;;

let y = x
;;
