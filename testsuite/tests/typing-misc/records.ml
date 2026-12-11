(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* undefined labels *)
type t = {x:int;y:int};;
{x=3;z=2};;
[%%expect.error {|
Line 2, characters 5-6:
2 | {x=3;z=2};;
         ^
Error: Unbound record field "z"
|}]
[%%expect.type {|
type t = { x : int; y : int; }
|}];;
fun {x=3;z=2} -> ();;
[%%expect.error {|
Line 1, characters 9-10:
1 | fun {x=3;z=2} -> ();;
             ^
Error: Unbound record field "z"
|}]
[%%expect.type {|
|}];;

(* mixed labels *)
{x=3; contents=2};;
[%%expect.error {|
Line 1, characters 6-14:
1 | {x=3; contents=2};;
          ^^^^^^^^
Error: The record field "contents" belongs to the type "'a ref"
       but is mixed here with fields of type "t"
|}]
[%%expect.type {|
|}];;

(* private types *)
type u = private {mutable u:int};;
{u=3};;
[%%expect.error {|
Line 2, characters 0-5:
2 | {u=3};;
    ^^^^^
Error: Cannot create values of the private type "u"
|}]
[%%expect.type {|
type u = private { mutable u : int; }
|}];;
fun x -> x.u <- 3;;
[%%expect.error {|
Line 1, characters 11-12:
1 | fun x -> x.u <- 3;;
               ^
Error: Cannot assign field "u" of the private type "u"
|}]
[%%expect.type {|
|}];;

(* Punning and abbreviations *)
module M = struct
  type t = {x: int; y: int}
end;;
[%%expect.type {|
module M : sig type t = { x : int; y : int; } end
|}];;

let f {M.x; y} = x+y;;
let r = {M.x=1; y=2};;
let z = f r;;
[%%expect.type {|
val f : M.t -> int
val r : M.t
val z : int
|}];;

(* messages *)
type foo = { mutable y:int };;
let f (r: int) = r.y <- 3;;
[%%expect.error {|
Line 2, characters 17-18:
2 | let f (r: int) = r.y <- 3;;
                     ^
Error: This expression has type "int" but an expression was expected of type
         "foo"
|}]
[%%expect.type {|
type foo = { mutable y : int; }
|}];;

let f (r: int) =
  match r with
  | { contents = 3 } -> ()
[%%expect.error {|
Line 3, characters 4-20:
3 |   | { contents = 3 } -> ()
        ^^^^^^^^^^^^^^^^
Error: This pattern matches values of type "int ref"
       but a pattern was expected which matches values of type "int"
|}]
[%%expect.type {|
|}];;



(* bugs *)
type foo = { y: int; z: int };;
type bar = { x: int };;
let f (r: bar) = ({ r with z = 3 } : foo)
[%%expect.error {|
Line 3, characters 20-21:
3 | let f (r: bar) = ({ r with z = 3 } : foo)
                        ^
Error: This expression has type "bar" but an expression was expected of type
         "foo"
|}]
[%%expect.type {|
type foo = { y : int; z : int; }
type bar = { x : int; }
|}];;

type foo = { x: int };;
let r : foo = { ZZZ.x = 2 };;
[%%expect.error {|
Line 2, characters 16-19:
2 | let r : foo = { ZZZ.x = 2 };;
                    ^^^
Error: Unbound module "ZZZ"
|}]
[%%expect.type {|
type foo = { x : int; }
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
{ true with contents = 0 };;
[%%expect.error {|
Line 1, characters 0-26:
1 | { true with contents = 0 };;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This expression has type "bool" which is not a record type.
|}]
[%%expect.type {|
|}];;

type ('a, 'b) t' = { fst : 'a; snd : 'b };;
let with_fst r fst = { r with fst };;
with_fst { fst=""; snd="" } 2;;
[%%expect.type {|
type ('a, 'b) t' = { fst : 'a; snd : 'b; }
val with_fst : ('a, 'b) t' -> 'c -> ('c, 'b) t'
- : (int, string) t'
|}];;

(* PR#7695 *)
type 'a t'' = { f : 'a; g : 'a };;
let x = { f = 12; g = 43 };;
{x with f = "hola"};;
[%%expect.error {|
Line 3, characters 0-19:
3 | {x with f = "hola"};;
    ^^^^^^^^^^^^^^^^^^^
Error: This expression has type "string t''"
       but an expression was expected of type "int t''"
       Type "string" is not compatible with type "int"
|}]
[%%expect.type {|
type 'a t'' = { f : 'a; g : 'a; }
val x : int t''
|}]

(* PR#7696 *)
let r = { (assert false) with contents = 1 } ;;
[%%expect.warn {|
Line 1, characters 8-44:
1 | let r = { (assert false) with contents = 1 } ;;
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 23 [useless-record-with]: all the fields are explicitly listed in this record:
  the "with" clause is useless.
|}]
[%%expect.type {|
val r : int ref
|}]

(* reexport *)

type ('a,'b) def = { x:int } constraint 'b = [> `A]

type arity = (int, [`A]) def = {x:int};;
[%%expect.error {|
Line 3, characters 0-38:
3 | type arity = (int, [`A]) def = {x:int};;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type
         "(int, [ `A ]) def"
       They have different arities.
|}]
[%%expect.type {|
type ('a, 'b) def = { x : int; } constraint 'b = [> `A ]
|}]

type ('a,'b) ct = (int,'b) def = {x:int};;
[%%expect.error {|
Line 1, characters 0-40:
1 | type ('a,'b) ct = (int,'b) def = {x:int};;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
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
       The original is a record, but this is a variant.
|}]
[%%expect.type {|
|}]

type d = { x:int; y : int }
type mut = d = {x:int; mutable y:int}
[%%expect.error {|
Line 2, characters 0-37:
2 | type mut = d = {x:int; mutable y:int}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "d"
       Fields do not match:
         "y : int;"
       is not the same as:
         "mutable y : int;"
       This is mutable and the original is not.
|}]
[%%expect.type {|
type d = { x : int; y : int; }
|}]

type missing = d = { x:int }
[%%expect.error {|
Line 1, characters 0-28:
1 | type missing = d = { x:int }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "d"
       An extra field, "y", is provided in the original definition.
|}]
[%%expect.type {|
|}]

type wrong_type = d = {x:float}
[%%expect.error {|
Line 1, characters 0-31:
1 | type wrong_type = d = {x:float}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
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

type mono = {foo:int}
type unboxed = mono = {foo:int} [@@unboxed]
[%%expect.error {|
Line 2, characters 0-43:
2 | type unboxed = mono = {foo:int} [@@unboxed]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "mono"
       Their internal representations differ:
       this definition uses unboxed representation.
|}]
[%%expect.type {|
type mono = { foo : int; }
|}]

type perm = d = {y:int; x:int}
[%%expect.error {|
Line 1, characters 0-30:
1 | type perm = d = {y:int; x:int}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "d"
       Fields "x" and "y" have been swapped.
|}]
[%%expect.type {|
|}]

type t = { f1 : int ; f2 : int }

let f () = { f1 = 0
        ; Coq__10.f2 = 0 }

[%%expect.error {|
Line 4, characters 10-17:
4 |         ; Coq__10.f2 = 0 }
              ^^^^^^^
Error: Unbound module "Coq__10"
|}]
[%%expect.type {|
type t = { f1 : int; f2 : int; }
|}]

module Coq__11 = struct
  type t = { f1 : int ; f2 : int; f3 : int }
end

let f () = { f1 = 0
           ; Coq__10.f2 = 0
           ; Coq__11.f3 = 0 }

[%%expect.error {|
Line 6, characters 13-20:
6 |            ; Coq__10.f2 = 0
                 ^^^^^^^
Error: Unbound module "Coq__10"
Hint:    Did you mean "Coq__11"?
|}]
[%%expect.type {|
module Coq__11 : sig type t = { f1 : int; f2 : int; f3 : int; } end
|}]

type a = unit
type b = a = { a : int }
[%%expect.error {|
Line 2, characters 0-24:
2 | type b = a = { a : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "a"
       The original is abstract, but this is a record.
|}]
[%%expect.type {|
type a = unit
|}]

type a = unit
type b = a = { a : int }
[%%expect.error {|
Line 2, characters 0-24:
2 | type b = a = { a : int }
    ^^^^^^^^^^^^^^^^^^^^^^^^
Error: This variant or record definition does not match that of type "a/2"
       The original is abstract, but this is a record.
|}]
[%%expect.type {|
type a = unit
|}]
