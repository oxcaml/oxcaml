(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/pr6633.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* If a module is used as a module type it should trigger the hint
   (even it is a typo). *)
module type Equal = sig end
[%%expect.type {|
module type Equal = sig end
|}]
module EqualF = struct end
[%%expect.type {|
module EqualF : sig end
|}]
module Foo = functor (E : EqualF) -> struct end
[%%expect.error {|
File "_", line 1, characters 26-32:
Error: Unbound module type EqualF
Hint: There is a module named EqualF, but modules are not module types
|}]

(* If a module type is used as a module it should trigger the hint. *)
module type S = sig type t val show: t -> string end
[%%expect.type {|
module type S = sig type t val show : t -> string end
|}]
let f (x: S.t ) = ()
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: Unbound module S
Hint: There is a module type named S, but module types are not modules
|}]

(* If a class type is used as a class it should trigger the hint. *)
class type ct = object method m: int end
[%%expect.type {|
class type ct = object method m : int end
|}]
class c = object inherit ct end
[%%expect.error {|
File "_", line 1, characters 25-27:
Error: Unbound class ct
Hint: There is a class type named ct, but classes are not class types.
|}]
