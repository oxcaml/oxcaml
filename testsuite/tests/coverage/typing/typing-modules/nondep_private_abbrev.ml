(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/nondep_private_abbrev.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Priv(_ : sig end) = struct
  type t = private [ `Foo of t ]
end
[%%expect.type {|
module Priv : sig end -> sig type t = private [ `Foo of t ] end
|}]

(* These two behave as though a functor was defined *)
module DirectPrivEta =
  (functor (X : sig end) -> Priv(X))(struct end)
[%%expect.type {|
module DirectPrivEta : sig type t : immutable_data with t end
|}]
