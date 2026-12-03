(* TEST
   flags = "-i-variance";
   oxpect;
*)

(* From testsuite/tests/typing-misc/constraints.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a t = 'a * 'b constraint _ * 'a = 'b t
[%%expect.error {|
File "_", line 1, characters 0-44:
Error: A type variable is unbound in this type declaration.
       In type 'a * 'b the variable 'b is unbound
|}]

class type ['a, 'b] a = object
  constraint 'a = 'b
  constraint 'a = int * int
  constraint 'b = float * float
end
[%%expect.error {|
File "_", line 3, characters 2-31:
Error: The class constraints are not consistent.
       Type int * int is not compatible with type float * float
       Type int is not compatible with type float
|}]

(* #11101 *)
type ('node,'self) extension = < node: 'node; self: 'self > as 'self
[%%expect.type {|
type (+!'node, !'a) extension = 'a
  constraint 'a = < node : 'node; self : 'a >
|}]
type 'ext node = < > constraint 'ext = ('ext node, 'self) extension
[%%expect.type {|
type !'a node = <  >
  constraint 'a = ('a node, < node : 'a node; self : 'b > as 'b) extension
|}]

class type ['node] extension =
  object ('self)
    method clone : 'self
    method node : 'node
  end
[%%expect.type {|
class type ['node] extension =
  object ('a) method clone : 'a method node : 'node end
|}]
type 'ext node = < >
  constraint 'ext = 'ext node #extension
[%%expect.type {|
type 'a node = <  > constraint 'a = < clone : 'a; node : 'a node; .. >
|}]

module Raise: sig val default_extension: 'a node extension as 'a end = struct
  let default_extension = failwith "Default_extension failure"
end
[%%expect.output {|
Fatal error: exception Failure("Default_extension failure")
[Process exit 2]
|}]
[%%expect.type {|
module Raise : sig val default_extension : 'a node extension as 'a end
|}]

(* Vanishing constraints should be checked during the translation *)
type 'a t = [`Foo]
[%%expect.type {|
type +-'a t = [ `Foo ]
|}]
type 'a cstr constraint 'a = float
[%%expect.type {|
type 'a cstr constraint 'a = float
|}]

type s = int
and r = [s cstr t | `Bar]
[%%expect.error {|
File "_", line 1, characters 0-12:
Error: This type constructor expands to type s = int
       but is used here with type float
|}]

(* PR #12334 *)
type 'a t = 'a foo foo
and 'a foo = int constraint 'a = int
[%%expect.error {|
File "_", line 1, characters 0-22:
Error: Constraints are not satisfied in this type.
       Type 'a foo should be an instance of int
       Type foo was considered abstract when checking constraints in this
       recursive type definition.
|}]

(* PR#13510 *)
type 'a x = [ `X of 'e ] constraint 'a = 'e list
[%%expect.type {|
type !'a x = [ `X of 'e ] constraint 'a = 'e list
|}]

type p = private [> a x]
and a = int list
[%%expect.type {|
type p = private [> a x ]
and a = int list
|}]

(* PR #13605 *)
type 'a t3 = < m : 'b. (int -> 'b) as 'a >
[%%expect.error {|
File "_", line 1, characters 23-40:
Error: This type 'a should be an instance of type int -> 'b
       The universal variable 'b would escape its scope
|}]
