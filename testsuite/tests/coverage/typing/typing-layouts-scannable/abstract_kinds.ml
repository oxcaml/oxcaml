(* TEST
 flags = "-extension layouts_alpha -w -181";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-scannable/abstract_kinds.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Separate scannable axis and k constraints combine *)
module type S = sig
  kind_ k
  type (_ : any separable) a
  type (_ : k) b
  type ('a : any) ab = 'a a * 'a b
  val f : ('a : k mod separable). 'a a -> 'a b
end
[%%expect.type {|
module type S =
  sig
    kind_ k
    type (_ : any separable) a
    type (_ : k) b
    type ('a : k separable) ab = 'a a * 'a b
    val f : ('a : k separable). 'a a -> 'a b
  end
|}]
