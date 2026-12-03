(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/applicative_functor_type.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module F(X : sig module type S module F : S end) = struct
  type t = X.F(Parsing).t
end
[%%expect.error {|
File "_", line 1, characters 11-14:
Error: The module X.F is of abstract type S, it cannot be applied
|}]

