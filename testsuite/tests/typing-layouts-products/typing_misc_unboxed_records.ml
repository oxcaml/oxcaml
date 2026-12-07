(* TEST
   {
     oxpect;
   }
*)
[@@@oxpect.stop_after "lambda"]

(* NOTE: When adding tests to this file, consider updating
   [typing-layouts-products/typing_misc_implicit_unboxed_records.ml] *)

type 'a ref_u = #{ contents : 'a }

(* This test is based on testsuite/tests/typing-misc/records.ml *)

(* undefined labels *)
type t = #{x:int;y:int};;
#{x=3;z=2};;
[%%expect.error {|
Line 1, characters 6-7:
1 | #{x=3;z=2};;
          ^
Error: Unbound unboxed record field "z"
|}]
[%%expect.type {|
|}];;
fun #{x=3;z=2} -> ();;
[%%expect.error {|
Line 1, characters 10-11:
1 | fun #{x=3;z=2} -> ();;
              ^
Error: Unbound unboxed record field "z"
|}]
[%%expect.type {|
|}];;

(* mixed labels *)
#{x=3; contents=2};;
[%%expect.error {|
Line 1, characters 7-15:
1 | #{x=3; contents=2};;
           ^^^^^^^^
Error: The unboxed record field "contents" belongs to the type "'a ref_u"
       but is mixed here with fields of type "t"
|}]
[%%expect.type {|
|}];;

(* private types *)
type u = private #{u:int};;
#{u=3};;
[%%expect.error {|
Line 1, characters 0-6:
1 | #{u=3};;
    ^^^^^^
Error: Cannot create values of the private type "u"
|}]
[%%expect.type {|
|}];;

(* Punning and abbreviations *)
module M = struct
  type t = #{x: int; y: int}
end;;
[%%expect.type {|
|}];;

let f #{M.x; y} = x+y;;
let r () = #{M.x=1; y=2};;
let z () = f (r ());;
[%%expect.type {|
|}];;

(* messages *)

let f (r: int) =
  match r with
  | #{ contents = 3 } -> ()
[%%expect.error {|
Line 3, characters 4-21:
3 |   | #{ contents = 3 } -> ()
        ^^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "int ref_u"
       but a pattern was expected which matches values of type "int"
|}]
[%%expect.type {|
|}];;



(* bugs *)
type foo = #{ y: int; z: int };;
type bar = #{ x: int };;
let f (r: bar) = (#{ r with z = 3 } : foo)
[%%expect.error {|
Line 1, characters 21-22:
1 | let f (r: bar) = (#{ r with z = 3 } : foo)
                         ^
Error: This expression has type "bar" but an expression was expected of type
         "foo"
|}]
[%%expect.type {|
|}];;

type foo = #{ x: int };;
let r : foo = #{ ZZZ.x = 2 };;
[%%expect.error {|
Line 1, characters 17-20:
1 | let r : foo = #{ ZZZ.x = 2 };;
                     ^^^
Error: Unbound module "ZZZ"
|}]
[%%expect.type {|
|}];;

(ZZZ.X : int option);;
[%%expect.error {|
Line 1, characters 1-4:
1 | (ZZZ.X : int option);;
     ^^^
Error: Unbound module "ZZZ"
|}]
[%%expect.type {|
|}];;

(* PR#5865 *)
let f (x : Complex.t) = x.Complex.z;;
[%%expect.error {|
Line 1, characters 26-35:
1 | let f (x : Complex.t) = x.Complex.z;;
                              ^^^^^^^^^
Error: Unbound record field "Complex.z"
|}]
[%%expect.type {|
|}];;

(* PR#6608 *)
#{ true with contents = 0 };;
[%%expect.error {|
Line 1, characters 0-27:
1 | #{ true with contents = 0 };;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "bool" which is not a unboxed record type.
|}]
[%%expect.type {|
|}];;

type ('a, 'b) t = #{ fst : 'a; snd : 'b };;
let with_fst r fst = #{ r with fst };;
let #{ fst;  snd} = with_fst #{ fst=""; snd="" } 2;;
[%%expect.type {|
|}];;

(* PR#7695 *)
type 'a t = #{ f : 'a; g : 'a }
[%%expect.error {|
Line 1, characters 0-31:
1 | type 'a t = #{ f : 'a; g : 'a }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/3".
Line 1, characters 0-41:
1 | type ('a, 'b) t = #{ fst : 'a; snd : 'b };;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 4-12:
1 | let with_fst r fst = #{ r with fst };;
        ^^^^^^^^
  The value "with_fst" has no valid type if "t/2" is shadowed.
|}];;
let x () = #{ f = 12; g = 43 };;
let foo () = let x = x () in #{x with f = "hola"};;
[%%expect.error {|
Line 1, characters 29-49:
1 | let foo () = let x = x () in #{x with f = "hola"};;
                                 ^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "string t"
       but an expression was expected of type "int t"
       Type "string" is not compatible with type "int"
|}]
[%%expect.type {|
|}]

(* PR#7696 *)
let r = #{ (assert false) with contents = 1 } ;;
[%%expect.warn {|
Line 1, characters 8-45:
1 | let r = #{ (assert false) with contents = 1 } ;;
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 23 [useless-record-with]: all the fields are explicitly listed in this unboxed record:
  the "with" clause is useless.
|}]
[%%expect.type {|
|}]

(* reexport *)

type ('a,'b) def = #{ x:int } constraint 'b = [> `A]

type arity = (int, [`A]) def = #{x:int};;
[%%expect.error {|
Line 1, characters 0-39:
1 | type arity = (int, [`A]) def = #{x:int};;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "(int, [ `A ]) def"
       They have different arities.
|}]
[%%expect.type {|
|}]

type ('a,'b) ct = (int,'b) def = #{x:int};;
[%%expect.error {|
Line 1, characters 0-41:
1 | type ('a,'b) ct = (int,'b) def = #{x:int};;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "(int, [> `A ]) def"
       Their parameters differ:
       The type "int" is not equal to the type "'a"
|}]
[%%expect.type {|
|}]

type ('a,'b) kind = ('a, 'b) def = A constraint 'b = [> `A];;
[%%expect.error {|
Line 1, characters 0-59:
1 | type ('a,'b) kind = ('a, 'b) def = A constraint 'b = [> `A];;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "('a, [> `A ]) def"
       The original is an unboxed record, but this is a variant.
|}]
[%%expect.type {|
|}]

type d = #{ x:int; y : int }
[%%expect.type {|
|}]

type missing = d = #{ x:int }
[%%expect.error {|
Line 1, characters 0-29:
1 | type missing = d = #{ x:int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "d"
       An extra field, "y", is provided in the original definition.
|}]
[%%expect.type {|
|}]

type wrong_type = d = #{x:float}
[%%expect.error {|
Line 1, characters 0-32:
1 | type wrong_type = d = #{x:float}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "d"
       1. Fields do not match:
         "x : int;"
       is not the same as:
         "x : float;"
       The type "int" is not equal to the type "float"
       2. An extra field, "y", is provided in the original definition.
|}]
[%%expect.type {|
|}]

type mono = #{foo:int}
type unboxed = mono = #{foo:int} [@@unboxed]
[%%expect.error {|
Line 1, characters 0-44:
1 | type unboxed = mono = #{foo:int} [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This type cannot be unboxed because
       [@@unboxed] may not be used on unboxed records.
|}]
[%%expect.type {|
|}]

type perm = d = #{y:int; x:int}
[%%expect.error {|
Line 1, characters 0-31:
1 | type perm = d = #{y:int; x:int}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "d"
       Fields "x" and "y" have been swapped.
|}]
[%%expect.type {|
|}]

type t = #{ f1 : int ; f2 : int }

let f () = #{ f1 = 0
        ; Coq__10.f2 = 0 }

[%%expect.error {|
Line 2, characters 10-17:
2 |         ; Coq__10.f2 = 0 }
              ^^^^^^^
Error: Unbound module "Coq__10"
|}]
[%%expect.type {|
|}]

module Coq__11 = struct
  type t = #{ f1 : int ; f2 : int; f3 : int }
end

let f () = #{ f1 = 0
           ; Coq__10.f2 = 0
           ; Coq__11.f3 = 0 }

[%%expect.error {|
Line 2, characters 13-20:
2 |            ; Coq__10.f2 = 0
                 ^^^^^^^
Error: Unbound module "Coq__10"
Hint:    Did you mean "Coq__11"?
|}]
[%%expect.type {|
|}]

type a = unit
type b = a = #{ a : int }
[%%expect.error {|
Line 1, characters 0-25:
1 | type b = a = #{ a : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "a"
       The original is abstract, but this is an unboxed record.
|}]
[%%expect.type {|
|}]

type a = unit
type b = a = #{ a : int }
[%%expect.error {|
Line 1, characters 0-25:
1 | type b = a = #{ a : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "a/2"
       The original is abstract, but this is an unboxed record.
|}]
[%%expect.type {|
|}]
