(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/anonymous.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module type S = sig
  module _ : sig end

  module rec A : sig
    type t = B.t
  end
  and _ : sig type t = A.t end
  and B : sig type t end
end
[%%expect.type {|
module type S =
  sig module rec A : sig type t = B.t end and B : sig type t end end
|}]
;;


