(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"];;

(* Ignore OCAMLRUNPARAM=b to be reproducible *)
Printexc.record_backtrace false;;
[%%expect.type {|
- : unit
|}]

type foo = ..
;;
[%%expect.type {|
type foo = ..
|}]

type foo +=
    A
  | B of int
;;
[%%expect.type {|
type foo += A | B of int
|}]

let is_a x =
  match x with
    A -> true
  | _ -> false
;;
[%%expect.type {|
val is_a : foo -> bool
|}]

(* The type must be open to create extension *)

type foo'
;;
[%%expect.error {|
|}]
[%%expect.type {|
type foo'
|}]

type foo' += A of int
;;
[%%expect.error {|
Line 1, characters 0-21:
1 | type foo' += A of int
    ^^^^^^^^^^^^^^^^^^^^^
Error: Type definition "foo'" is not extensible
|}]
[%%expect.type {|
|}]

(* The type must be public to create extension *)

type foo_6 = private ..
;;
[%%expect.type {|
type foo_6 = private ..
|}]

type foo_6 += A of int
;;
[%%expect.error {|
Line 1, characters 14-22:
1 | type foo_6 += A of int
                  ^^^^^^^^
Error: Cannot extend private type definition foo_6
|}]
[%%expect.type {|
|}]

(* The type parameters must match *)

type 'a foo_9 = ..
;;
[%%expect.type {|
type 'a foo_9 = ..
|}]

type ('a, 'b) foo_9 += A of int
;;
[%%expect.error {|
Line 1, characters 0-31:
1 | type ('a, 'b) foo_9 += A of int
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This extension does not match the definition of type "foo_9"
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
module type S = sig type foo = private .. type foo += A of float end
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

type foo_11 = ..
;;
[%%expect.type {|
type foo_11 = ..
|}]

module M = struct
  type foo_11 +=
      A of int
    | B of string

  type foo_11 +=
      C of int
    | D of float
end
;;
[%%expect.type {|
module M :
  sig
    type foo_11 += A of int | B of string
    type foo_11 += C of int | D of float

  end
|}]

module type S = sig
  type foo_11 +=
      B of string
    | C of int

  type foo_11 += D of float

  type foo_11 += A of int
end
;;
[%%expect.type {|
module type S =
  sig
    type foo_11 += B of string | C of int
    type foo_11 += D of float
    type foo_11 += A of int
  end
|}]

module M_S = (M : S)
;;
[%%expect.type {|
module M_S : S
|}]

(* Extensions can be GADTs *)

type 'a foo_12 = ..
;;
[%%expect.type {|
type 'a foo_12 = ..
|}]

type _ foo_12 +=
    A : int -> int foo_12
  | B : int foo_12
;;
[%%expect.type {|
type _ foo_12 += A : int -> int foo_12 | B : int foo_12
|}]

let get_num : type a. a foo_12 -> a -> a option = fun f i1 ->
    match f with
        A i2 -> Some (i1 + i2)
     |  _ -> None
;;
[%%expect.type {|
val get_num : 'a foo_12 -> 'a -> 'a option
|}]

(* Extensions can have inline records (regression test for #9970) *)
type _ inline = ..
type 'a inline += X of {x : 'a}
;;
[%%expect.type {|
type _ inline = ..
type 'a inline += X of { x : 'a; }
|}]

let _ = X {x = 1};;
[%%expect.type {|
- : int inline
|}]

let must_be_polymorphic = fun x -> X {x};;
[%%expect.type {|
val must_be_polymorphic : 'a -> 'a inline
|}]

let must_be_polymorphic : 'a . 'a -> 'a inline = fun x -> X {x};;
[%%expect.type {|
val must_be_polymorphic : 'a -> 'a inline
|}]

(* Extensions must obey constraints *)

type 'a foo'' = .. constraint 'a = [> `Var ]
;;
[%%expect.type {|
type 'a foo'' = .. constraint 'a = [> `Var ]
|}]

type 'a foo'' += A of 'a
;;
[%%expect.type {|
type 'a foo'' += A of 'a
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

type 'a foo'' += B : int foo''
;;
[%%expect.error {|
Line 1, characters 21-24:
1 | type 'a foo'' += B : int foo''
                         ^^^
Error: This type "int" should be an instance of type "[> `Var ]"
|}]
[%%expect.type {|
|}]

(* Signatures can make an extension private *)

type foo_3 = ..
;;
[%%expect.type {|
type foo_3 = ..
|}]

module M = struct type foo_3 += A of int end
;;
[%%expect.type {|
module M : sig type foo_3 += A of int end
|}]

let a1 = M.A 10
;;
[%%expect.type {|
val a1 : foo_3
|}]

module type S = sig type foo_3 += private A of int end
;;
[%%expect.type {|
module type S = sig type foo_3 += private A of int end
|}]

module M_S = (M : S)
;;
[%%expect.type {|
module M_S : S
|}]

let is_s x =
  match x with
    M_S.A _ -> true
  | _ -> false
;;
[%%expect.type {|
val is_s : foo_3 -> bool
|}]

let a2 = M_S.A 20
;;
[%%expect.error {|
Line 1, characters 9-17:
1 | let a2 = M_S.A 20
             ^^^^^^^^
Error: Cannot use private constructor "A" to create values of type "foo_3"
|}]
[%%expect.type {|
|}]

(* Signatures must respect the type of the constructor *)

type ('a, 'b) bar = ..
[%%expect.type {|
type ('a, 'b) bar = ..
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

type foo_7 = ..
;;
[%%expect.type {|
type foo_7 = ..
|}]

module M = struct type foo_7 += A1 of int end
;;
[%%expect.type {|
module M : sig type foo_7 += A1 of int end
|}]

type foo_7 += A2 = M.A1
;;
[%%expect.type {|
type foo_7 += A2 of int
|}]

type bar = ..
;;
[%%expect.type {|
type bar = ..
|}]

type bar += A3 = M.A1
;;
[%%expect.error {|
Line 1, characters 17-21:
1 | type bar += A3 = M.A1
                     ^^^^
Error: The constructor "M.A1" has type "foo_7" but was expected to be of type "bar"
|}]
[%%expect.type {|
|}]

module M = struct type foo_7 += private B1 of int end
;;
[%%expect.type {|
module M : sig type foo_7 += private B1 of int end
|}]

type foo_7 += private B2 = M.B1
;;
[%%expect.type {|
type foo_7 += private B2 of int
|}]

type foo_7 += B3 = M.B1
;;
[%%expect.error {|
Line 1, characters 19-23:
1 | type foo_7 += B3 = M.B1
                       ^^^^
Error: The constructor "M.B1" is private
|}]
[%%expect.type {|
|}]

type foo_7 += C = Unknown
;;
[%%expect.error {|
Line 1, characters 18-25:
1 | type foo_7 += C = Unknown
                      ^^^^^^^
Error: Unbound constructor "Unknown"
|}]
[%%expect.type {|
|}]

(* Extensions can be rebound even if type is private *)

module M : sig type foo = private .. type foo += A1 of int end
  = struct type foo = .. type foo += A1 of int end;;
[%%expect.type {|
module M : sig type foo = private .. type foo += A1 of int end
|}]

type M.foo += A2 = M.A1;;
[%%expect.type {|
type M.foo += A2 of int
|}]

(* Rebinding handles abbreviations *)

type 'a foo_4 = ..
;;
[%%expect.type {|
type 'a foo_4 = ..
|}]

type 'a foo1 = 'a foo_4 = ..
;;
[%%expect.type {|
type 'a foo1 = 'a foo_4 = ..
|}]

type 'a foo2 = 'a foo_4 = ..
;;
[%%expect.type {|
type 'a foo2 = 'a foo_4 = ..
|}]

type 'a foo1 +=
    A of int
  | B of 'a
  | C : int foo1
;;
[%%expect.type {|
type 'a foo1 += A of int | B of 'a | C : int foo1
|}]

type 'a foo2 +=
    D = A
  | E = B
  | F = C
;;
[%%expect.type {|
type 'a foo2 += D of int | E of 'a | F : int foo2
|}]

(* Extensions must obey variances *)

type +'a foo_10 = ..
;;
[%%expect.type {|
type +'a foo_10 = ..
|}]

type 'a foo_10 += A of (int -> 'a)
;;
[%%expect.type {|
type 'a foo_10 += A of (int -> 'a)
|}]

type 'a foo_10 += B of ('a -> int)
;;
[%%expect.error {|
Line 1, characters 0-34:
1 | type 'a foo_10 += B of ('a -> int)
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
[%%expect.type {|
|}]

type _ foo_10 += C : ('a -> int) -> 'a foo_10
;;
[%%expect.error {|
Line 1, characters 0-45:
1 | type _ foo_10 += C : ('a -> int) -> 'a foo_10
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be covariant,
       but it is contravariant.
|}]
[%%expect.type {|
|}]

type 'a bar = ..
;;
[%%expect.type {|
type 'a bar = ..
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
type -'b poly_and_contravariant = .. constraint 'b = < x : 'a. 'a -> 'a; .. >
|}]

(* Exceptions are compatible with extensions *)

module M' : sig
  type exn +=
      Foo of int * float
    | Bar : 'a list -> exn
end = struct
  exception Bar : 'a list -> exn
  exception Foo of int * float
end
;;
[%%expect.type {|
module M' : sig type exn += Foo of int * float | Bar : 'a list -> exn  end
|}]

module M'' : sig
  exception Bar : 'a list -> exn
  exception Foo of int * float
end = struct
  type exn +=
      Foo of int * float
    | Bar : 'a list -> exn
end
;;
[%%expect.type {|
module M'' :
  sig exception Bar : 'a list -> exn exception Foo of int * float end
|}]

exception Foo of int * float
;;
[%%expect.type {|
exception Foo of int * float
|}]

exception Bar : 'a list -> exn
;;
[%%expect.type {|
exception Bar : 'a list -> exn
|}]

module M_3 : sig
  type exn +=
      Foo of int * float
    | Bar : 'a list -> exn
end = struct
  exception Bar = Bar
  exception Foo = Foo
end
;;
[%%expect.type {|
module M_3 : sig type exn += Foo of int * float | Bar : 'a list -> exn  end
|}]

(* Test toplevel printing *)

type foo_5 = ..
;;
[%%expect.type {|
type foo_5 = ..
|}]

type foo_5 +=
    Foo of int * int option
  | Bar of int option
;;
[%%expect.type {|
type foo_5 += Foo of int * int option | Bar of int option
|}]

let x = Foo(3, Some 4), Bar(Some 5) (* Prints Foo and Bar successfully *)
;;
[%%expect.type {|
val x : foo_5 * foo_5
|}]

type foo_5 += Foo of string
;;
[%%expect.type {|
type foo_5 += Foo of string
|}]

let y = x (* Prints Bar but not Foo (which has been shadowed) *)
;;
[%%expect.type {|
val y : foo_5 * foo_5
|}]

exception Foo of int * int option
;;
[%%expect.type {|
exception Foo of int * int option
|}]

exception Bar of int option
;;
[%%expect.type {|
exception Bar of int option
|}]

let x = Foo(3, Some 4), Bar(Some 5) (* Prints Foo and Bar successfully *)
;;
[%%expect.type {|
val x : exn * exn
|}]

type foo_5 += Foo of string
;;
[%%expect.type {|
type foo_5 += Foo of string
|}]

let y = x (* Prints Bar and part of Foo (which has been shadowed) *)
;;
[%%expect.type {|
val y : exn * exn
|}]

module Empty = struct end
module F(X:sig end) = struct
  type t = ..
  type t += A
end
let x = let open F(Empty) in (A:F(Empty).t) (* A is not printed *)
[%%expect.type {|
module Empty : sig end
module F : functor (X : sig end) -> sig type t = .. type t += A end
val x : F(Empty).t
|}]


(* Test Obj functions *)

type foo_8 = ..
;;
[%%expect.type {|
type foo_8 = ..
|}]

type foo_8 +=
    Foo
  | Bar of int
;;
[%%expect.type {|
type foo_8 += Foo | Bar of int
|}]

let extension_name e = Obj.Extension_constructor.name
    (Obj.Extension_constructor.of_val e)
;;
[%%expect.type {|
val extension_name : 'a -> string
|}]

let extension_id e = Obj.Extension_constructor.id
    (Obj.Extension_constructor.of_val e)
;;
[%%expect.type {|
val extension_id : 'a -> int
|}]

let n1 = extension_name Foo
;;
[%%expect.type {|
val n1 : string
|}]

let n2 = extension_name (Bar 1)
;;
[%%expect.type {|
val n2 : string
|}]

let t = (extension_id (Bar 2)) = (extension_id (Bar 3))
;;
[%%expect.type {|
val t : bool
|}]

let f = (extension_id (Bar 2)) = (extension_id Foo)
;;
[%%expect.type {|
val f : bool
|}]

let is_foo x = (extension_id Foo) = (extension_id x)
;;
[%%expect.type {|
val is_foo : 'a -> bool
|}]

type foo_8 += Foo
;;
[%%expect.type {|
type foo_8 += Foo
|}]

let f = is_foo Foo
;;
[%%expect.type {|
val f : bool
|}]

let _ = Obj.Extension_constructor.of_val 7
;;
[%%expect.type {|
- : Obj.Extension_constructor.t
|}]

let _ = Obj.Extension_constructor.of_val (object method m = 3 end)
;;
[%%expect.type {|
- : Obj.Extension_constructor.t
|}]
