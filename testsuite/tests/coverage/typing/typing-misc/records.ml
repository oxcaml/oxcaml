(* TEST
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-misc/records.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* private types *)
type u = private {mutable u:int}
[%%expect.type {|
type u = private { mutable u : int; }
|}];;
{u=3}
[%%expect.error {|
File "_", line 1, characters 0-5:
Error: Cannot create values of the private type u
|}];;
;;

(* PR#5865 *)
let f (x : Complex.t) = x.Complex.z
[%%expect.error {|
File "_", line 1, characters 26-35:
Error: Unbound record field Complex.z
|}]
;;

(* PR#6608 *)
{ true with contents = 0 }
[%%expect.error {|
File "_", line 1, characters 0-26:
Error: This expression has type bool which is not a record type.
|}];;
;;

(* PR#7696 *)
let r = { (assert false) with contents = 1 }
[%%expect.output {|
Fatal error: exception Assert_failure("<phrase_4>", 0, 10)
[Process exit 2]
|}]
[%%expect.warn {|
File "_", line 1, characters 8-44:
Warning 23 [useless-record-with]: all the fields are explicitly listed in this record:
  the with clause is useless.
|}]
[%%expect.type {|
val r : int ref
|}]

(* reexport *)
type ('a,'b) def = { x:int } constraint 'b = [> `A]
[%%expect.type {|
type ('a, 'b) def = { x : int; } constraint 'b = [> `A ]
|}]

type arity = (int, [`A]) def = {x:int}
[%%expect.error {|
File "_", line 1, characters 0-38:
Error: This variant or record definition does not match that of type
         (int, [ `A ]) def
       They have different arities.
|}]

type ('a,'b) ct = (int,'b) def = {x:int}
[%%expect.error {|
File "_", line 1, characters 0-40:
Error: This variant or record definition does not match that of type
         (int, [> `A ]) def
       Their parameters differ:
       The type int is not equal to the type 'a
|}]

type d = { x:int; y : int }
[%%expect.type {|
type d = { x : int; y : int; }
|}]
type mut = d = {x:int; mutable y:int}
[%%expect.error {|
File "_", line 1, characters 0-37:
Error: This variant or record definition does not match that of type d
       Fields do not match:
         y : int;
       is not the same as:
         mutable y : int;
       This is mutable and the original is not.
|}]

type missing = d = { x:int }
[%%expect.error {|
File "_", line 1, characters 0-28:
Error: This variant or record definition does not match that of type d
       An extra field, y, is provided in the original definition.
|}]

type wrong_type = d = {x:float}
[%%expect.error {|
File "_", line 1, characters 0-31:
Error: This variant or record definition does not match that of type d
       1. Fields do not match:
         x : int;
       is not the same as:
         x : float;
       The type int is not equal to the type float
       2. An extra field, y, is provided in the original definition.
|}]

type mono = {foo:int}
[%%expect.type {|
type mono = { foo : int; }
|}]
type unboxed = mono = {foo:int} [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 0-43:
Error: This variant or record definition does not match that of type mono
       Their internal representations differ:
       this definition uses unboxed representation.
|}]

type perm = d = {y:int; x:int}
[%%expect.error {|
File "_", line 1, characters 0-30:
Error: This variant or record definition does not match that of type d
       Fields x and y have been swapped.
|}]

type a = unit
[%%expect.type {|
type a = unit
|}]
type b = a = { a : int }
[%%expect.error {|
File "_", line 1, characters 0-24:
Error: This variant or record definition does not match that of type a
       The original is abstract, but this is a record.
|}]
