(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"];;

(* Ignore OCAMLRUNPARAM=b to be reproducible *)
Printexc.record_backtrace false;;
[%%expect.type {|
|}]

type foo = ..
;;
[%%expect.type {|
|}]

type foo +=
    A
  | B of int
;;
[%%expect.type {|
|}]

let is_a x =
  match x with
    A -> true
  | _ -> false
;;
[%%expect.type {|
|}]

(* The type must be open to create extension *)

type foo
;;
[%%expect.error {|
Line 1, characters 0-8:
1 | type foo
    ^^^^^^^^
Error: Illegal shadowing of included type "foo/2" by "foo/3".
Line 1, characters 0-13:
1 | type foo = ..
    ^^^^^^^^^^^^^
  Type "foo/2" came from this include.
Line 1, characters 4-8:
1 | let is_a x =
        ^^^^
  The value "is_a" has no valid type if "foo/2" is shadowed.
|}]
[%%expect.type {|
|}]

type foo += A of int
;;
[%%expect.error {|
Line 1, characters 0-20:
1 | type foo += A of int
    ^^^^^^^^^^^^^^^^^^^^
Error: Type definition "foo" is not extensible
|}]
[%%expect.type {|
|}]

(* The type must be public to create extension *)

type foo = private ..
;;
[%%expect.type {|
|}]

type foo += A of int
;;
[%%expect.error {|
Line 1, characters 12-20:
1 | type foo += A of int
                ^^^^^^^^
Error: Cannot extend private type definition foo
|}]
[%%expect.type {|
|}]

(* The type parameters must match *)

type 'a foo = ..
;;
[%%expect.type {|
|}]

type ('a, 'b) foo += A of int
;;
[%%expect.error {|
Line 1, characters 0-29:
1 | type ('a, 'b) foo += A of int
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This extension does not match the definition of type "foo"
       They have different arities.
|}]
[%%expect.type {|
|}]

(* In a signature the type can be private *)

module type S =
sig
  type foo = private ..
  type foo += A of float
end
;;
[%%expect.type {|
|}]

(* But it must still be extensible *)

module type S =
sig
  type foo
  type foo += B of float
end
;;
[%%expect.error {|
Line 4, characters 2-24:
4 |   type foo += B of float
      ^^^^^^^^^^^^^^^^^^^^^^
Error: Type definition "foo" is not extensible
|}]
[%%expect.type {|
|}]

(* Signatures can change the grouping of extensions *)

type foo = ..
;;
[%%expect.type {|
|}]

module M = struct
  type foo +=
      A of int
    | B of string

  type foo +=
      C of int
    | D of float
end
;;
[%%expect.type {|
|}]

module type S = sig
  type foo +=
      B of string
    | C of int

  type foo += D of float

  type foo += A of int
end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.type {|
|}]

(* Extensions can be GADTs *)

type 'a foo = ..
;;
[%%expect.type {|
|}]

type _ foo +=
    A : int -> int foo
  | B : int foo
;;
[%%expect.type {|
|}]

let get_num : type a. a foo -> a -> a option = fun f i1 ->
    match f with
        A i2 -> Some (i1 + i2)
     |  _ -> None
;;
[%%expect.type {|
|}]

(* Extensions can have inline records (regression test for #9970) *)
type _ inline = ..
type 'a inline += X of {x : 'a}
;;
[%%expect.type {|
|}]

let _ = X {x = 1};;
[%%expect.type {|
|}]

let must_be_polymorphic = fun x -> X {x};;
[%%expect.type {|
|}]

let must_be_polymorphic : 'a . 'a -> 'a inline = fun x -> X {x};;
[%%expect.type {|
|}]

(* Extensions must obey constraints *)

type 'a foo = .. constraint 'a = [> `Var ]
;;
[%%expect.type {|
|}]

type 'a foo += A of 'a
;;
[%%expect.type {|
|}]

let a = A 9
;;
[%%expect.error {|
Line 1, characters 10-11:
1 | let a = A 9
              ^
Error: The constant "9" has type "int" but an expression was expected of type
         "[> `Var ]"
|}]
[%%expect.type {|
|}]

type 'a foo += B : int foo
;;
[%%expect.error {|
Line 1, characters 19-22:
1 | type 'a foo += B : int foo
                       ^^^
Error: This type "int" should be an instance of type "[> `Var ]"
|}]
[%%expect.type {|
|}]

(* Signatures can make an extension private *)

type foo = ..
;;
[%%expect.type {|
|}]

module M = struct type foo += A of int end
;;
[%%expect.type {|
|}]

let a1 = M.A 10
;;
[%%expect.type {|
|}]

module type S = sig type foo += private A of int end
;;
[%%expect.type {|
|}]

module M_S = (M : S)
;;
[%%expect.type {|
|}]

let is_s x =
  match x with
    M_S.A _ -> true
  | _ -> false
;;
[%%expect.type {|
|}]

let a2 = M_S.A 20
;;
[%%expect.error {|
Line 1, characters 9-17:
1 | let a2 = M_S.A 20
             ^^^^^^^^
Error: Cannot use private constructor "A" to create values of type "foo"
|}]
[%%expect.type {|
|}]

(* Signatures must respect the type of the constructor *)

type ('a, 'b) bar = ..
[%%expect.type {|
|}]

module M : sig
  type ('a, 'b) bar += A of int
end = struct
  type ('a, 'b) bar += A of float
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('a, 'b) bar += A of float
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) bar += A of float end
       is not included in
         sig type ('a, 'b) bar += A of int end
       Extension declarations do not match:
         type ('a, 'b) bar += A of float
       is not included in
         type ('a, 'b) bar += A of int
       Constructors do not match:
         "A of float"
       is not the same as:
         "A of int"
       The type "float" is not equal to the type "int"
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a, 'b) bar += A of 'a
end = struct
  type ('a, 'b) bar += A of 'b
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('a, 'b) bar += A of 'b
5 | end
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
         "A of 'b"
       is not the same as:
         "A of 'a"
       The type "'b" is not equal to the type "'a"
|}]
[%%expect.type {|
|}]

module M : sig
  type ('a, 'b) bar = A of 'a
end = struct
  type ('b, 'a) bar = A of 'a
end;;
(* CR reisenberg: Similar to an unfortunate change in variants_errors_test.ml. *)
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('b, 'a) bar = A of 'a
5 | end..
Error: Signature mismatch:
       Modules do not match:
         sig type ('b, 'a) bar = A of 'a end
       is not included in
         sig type ('a, 'b) bar = A of 'a end
       Type declarations do not match:
         type ('b, 'a) bar = A of 'a
       is not included in
         type ('a, 'b) bar = A of 'a
       Constructors do not match:
         "A of 'b"
       is not the same as:
         "A of 'a"
       The type "'b" is not equal to the type "'a"
|}]
[%%expect.type {|
|}];;


module M : sig
  type ('a, 'b) bar += A : 'c -> ('c, 'd) bar
end = struct
  type ('a, 'b) bar += A : 'd -> ('c, 'd) bar
end
[%%expect.error {|
Lines 3-5, characters 6-3:
3 | ......struct
4 |   type ('a, 'b) bar += A : 'd -> ('c, 'd) bar
5 | end
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) bar += A : 'd -> ('c, 'd) bar end
       is not included in
         sig type ('a, 'b) bar += A : 'c -> ('c, 'd) bar end
       Extension declarations do not match:
         type ('a, 'b) bar += A : 'd -> ('c, 'd) bar
       is not included in
         type ('a, 'b) bar += A : 'c -> ('c, 'd) bar
       Constructors do not match:
         "A : 'd -> ('c, 'd) bar"
       is not the same as:
         "A : 'c -> ('c, 'd) bar"
       The type "'d" is not equal to the type "'c"
|}]
[%%expect.type {|
|}]

(* Extensions can be rebound *)

type foo = ..
;;
[%%expect.type {|
|}]

module M = struct type foo += A1 of int end
;;
[%%expect.type {|
|}]

type foo += A2 = M.A1
;;
[%%expect.type {|
|}]

type bar = ..
;;
[%%expect.type {|
|}]

type bar += A3 = M.A1
;;
[%%expect.error {|
Line 1, characters 17-21:
1 | type bar += A3 = M.A1
                     ^^^^
Error: The constructor "M.A1" has type "foo" but was expected to be of type "bar"
|}]
[%%expect.type {|
|}]

module M = struct type foo += private B1 of int end
;;
[%%expect.type {|
|}]

type foo += private B2 = M.B1
;;
[%%expect.type {|
|}]

type foo += B3 = M.B1
;;
[%%expect.error {|
Line 1, characters 17-21:
1 | type foo += B3 = M.B1
                     ^^^^
Error: The constructor "M.B1" is private
|}]
[%%expect.type {|
|}]

type foo += C = Unknown
;;
[%%expect.error {|
Line 1, characters 16-23:
1 | type foo += C = Unknown
                    ^^^^^^^
Error: Unbound constructor "Unknown"
|}]
[%%expect.type {|
|}]

(* Extensions can be rebound even if type is private *)

module M : sig type foo = private .. type foo += A1 of int end
  = struct type foo = .. type foo += A1 of int end;;
[%%expect.type {|
|}]

type M.foo += A2 = M.A1;;
[%%expect.type {|
|}]

(* Rebinding handles abbreviations *)

type 'a foo = ..
;;
[%%expect.type {|
|}]

type 'a foo1 = 'a foo = ..
;;
[%%expect.type {|
|}]

type 'a foo2 = 'a foo = ..
;;
[%%expect.type {|
|}]

type 'a foo1 +=
    A of int
  | B of 'a
  | C : int foo1
;;
[%%expect.type {|
|}]

type 'a foo2 +=
    D = A
  | E = B
  | F = C
;;
[%%expect.type {|
|}]

(* Extensions must obey variances *)

type +'a foo = ..
;;
[%%expect.type {|
|}]

type 'a foo += A of (int -> 'a)
;;
[%%expect.type {|
|}]

type 'a foo += B of ('a -> int)
;;
[%%expect.error {|
Line 1, characters 0-31:
1 | type 'a foo += B of ('a -> int)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
[%%expect.type {|
|}]

type _ foo += C : ('a -> int) -> 'a foo
;;
[%%expect.error {|
Line 1, characters 0-39:
1 | type _ foo += C : ('a -> int) -> 'a foo
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
[%%expect.type {|
|}]

type 'a bar = ..
;;
[%%expect.type {|
|}]

type +'a bar += D of (int -> 'a)
;;
[%%expect.error {|
Line 1, characters 0-32:
1 | type +'a bar += D of (int -> 'a)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This extension does not match the definition of type "bar"
       Their variances do not agree.
|}]
[%%expect.type {|
|}]

type -'a poly_and_contravariant = .. constraint <x: 'a. 'a -> 'a; ..> = 'a
type 'a poly_and_contravariant += A | X of 'a
[%%expect.error {|
Line 2, characters 0-45:
2 | type 'a poly_and_contravariant += A | X of 'a
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In the extension constructor
         type 'a poly_and_contravariant += X of 'a
       the type variable "'a" has a variance that
       is not reflected by its occurrence in type parameters.
       It was expected to be contravariant, but it is covariant.
|}]
[%%expect.type {|
|}]

(* Exceptions are compatible with extensions *)

module M : sig
  type exn +=
      Foo of int * float
    | Bar : 'a list -> exn
end = struct
  exception Bar : 'a list -> exn
  exception Foo of int * float
end
;;
[%%expect.type {|
|}]

module M : sig
  exception Bar : 'a list -> exn
  exception Foo of int * float
end = struct
  type exn +=
      Foo of int * float
    | Bar : 'a list -> exn
end
;;
[%%expect.type {|
|}]

exception Foo of int * float
;;
[%%expect.type {|
|}]

exception Bar : 'a list -> exn
;;
[%%expect.type {|
|}]

module M : sig
  type exn +=
      Foo of int * float
    | Bar : 'a list -> exn
end = struct
  exception Bar = Bar
  exception Foo = Foo
end
;;
[%%expect.type {|
|}]

(* Test toplevel printing *)

type foo = ..
;;
[%%expect.type {|
|}]

type foo +=
    Foo of int * int option
  | Bar of int option
;;
[%%expect.type {|
|}]

let x = Foo(3, Some 4), Bar(Some 5) (* Prints Foo and Bar successfully *)
;;
[%%expect.type {|
|}]

type foo += Foo of string
;;
[%%expect.type {|
|}]

let y = x (* Prints Bar but not Foo (which has been shadowed) *)
;;
[%%expect.type {|
|}]

exception Foo of int * int option
;;
[%%expect.type {|
|}]

exception Bar of int option
;;
[%%expect.type {|
|}]

let x = Foo(3, Some 4), Bar(Some 5) (* Prints Foo and Bar successfully *)
;;
[%%expect.type {|
|}]

type foo += Foo of string
;;
[%%expect.type {|
|}]

let y = x (* Prints Bar and part of Foo (which has been shadowed) *)
;;
[%%expect.type {|
|}]

module Empty = struct end
module F(X:sig end) = struct
  type t = ..
  type t += A
end
let x = let open F(Empty) in (A:F(Empty).t) (* A is not printed *)
[%%expect.type {|
|}]


(* Test Obj functions *)

type foo = ..
;;
[%%expect.type {|
|}]

type foo +=
    Foo
  | Bar of int
;;
[%%expect.type {|
|}]

let extension_name e = Obj.Extension_constructor.name
    (Obj.Extension_constructor.of_val e)
;;
[%%expect.type {|
|}]

let extension_id e = Obj.Extension_constructor.id
    (Obj.Extension_constructor.of_val e)
;;
[%%expect.type {|
|}]

let n1 = extension_name Foo
;;
[%%expect.type {|
|}]

let n2 = extension_name (Bar 1)
;;
[%%expect.type {|
|}]

let t = (extension_id (Bar 2)) = (extension_id (Bar 3))
;;
[%%expect.type {|
|}]

let f = (extension_id (Bar 2)) = (extension_id Foo)
;;
[%%expect.type {|
|}]

let is_foo x = (extension_id Foo) = (extension_id x)
;;
[%%expect.type {|
|}]

type foo += Foo
;;
[%%expect.type {|
|}]

let f = is_foo Foo
;;
[%%expect.type {|
|}]

let _ = Obj.Extension_constructor.of_val 7
;;
[%%expect.type {|
|}]

let _ = Obj.Extension_constructor.of_val (object method m = 3 end)
;;
[%%expect.type {|
|}]
