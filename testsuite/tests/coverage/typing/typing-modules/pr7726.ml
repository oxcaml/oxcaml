(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/pr7726.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type T = sig type t end
[%%expect.type {|
module type T = sig type t end
|}]
module Fix(F:(T -> T)) = struct
  module rec Fixed : T with type t = F(Fixed).t = F(Fixed)
end
[%%expect.type {|
module Fix :
  functor (F : T -> T) ->
    sig module rec Fixed : sig type t = F(Fixed).t end end
|}]

(* Extra tests for GPR#1676 *)
module F() = struct type t end
[%%expect.type {|
module F : functor () -> sig type t end
|}]
module M = struct end
[%%expect.type {|
module M : sig end
|}]
type t = F(M).t
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The functor F is generative, it cannot be applied in type expressions
|}]
