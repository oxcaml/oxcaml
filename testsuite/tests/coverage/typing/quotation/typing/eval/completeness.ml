(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/eval/completeness.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(** Subsumption **)

module F (M : sig
  val x : 'a eval
end ) : sig
  val x : int
end = M
[%%expect.type {|
module F : functor (M : sig val x : 'a eval end) -> sig val x : int end
|}]
