(* TEST
 flags = "-extension-universe upstream_compatible";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-or-null/separability_upstream_compatible.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* For tests of [@@unboxed] existentials whose acceptance depends on the
   flat float array optimization, see separability_upstream_compatible-no-flat-float-array.ml. *)

(* [non_float] annotations allow us to bypass this check, but are erased. *)
type 'a non_float : value mod non_float
[%%expect.type {|
type 'a non_float : value non_float
|}]

type packed = P : 'a non_float -> packed [@@unboxed]
[%%expect.warn {|
File "_", line 1, characters 0-52:
Warning 187 [incompatible-with-upstream]: This type relies on OxCaml's extended separability checking
  and would not be accepted by upstream OCaml.
|}]
[%%expect.type {|
type packed = P : 'a non_float -> packed [@@unboxed]
|}]



