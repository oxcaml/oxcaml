(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/private.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M :
     sig type t = private [< `A | `B of string] end
= struct type t = [`A|`B of string] end
[%%expect.type {|
module M : sig type t = private [< `A | `B of string ] end
|}]


