(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-sigsubst/sig_local_aliases.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M = struct
  type t
end
[%%expect.type {|
module M : sig type t end
|}]


module F(X : sig type t end) = struct
  type t = X.t
end
[%%expect.type {|
module F : functor (X : sig type t end) -> sig type t = X.t end
|}]


module type Accepted2 = sig
  module N := F(M)

  val foo : N.t -> int
end
[%%expect.type {|
module type Accepted2 = sig val foo : F(M).t -> int end
|}]


type ('a, 'b) foo = Foo
[%%expect.type {|
type ('a, 'b) foo = Foo
|}]

type 'a s = 'b list constraint 'a = (int, 'b) foo
[%%expect.type {|
type 'a s = 'b list constraint 'a = (int, 'b) foo
|}]

module type S = sig
  type 'a t := 'a s * bool
  type 'a bar = (int, 'a) foo
  val x : string bar t
end
[%%expect.error {|
File "_", line 1, characters 2-26:
Error: Destructive substitutions are not supported for constrained 
       types (other than when replacing a type constructor with 
       a type constructor with the same arguments).
|}]

