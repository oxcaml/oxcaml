(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-external/old_style_attributes.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* Every attribute is printed with every other one. *)
module type S = sig
  external j : int -> int = "j" [@@only_generative_effects] [@@builtin]
  external k : float -> float = "k_byte" "k" [@@unboxed] [@@no_effects]
    [@@no_coeffects] [@@builtin] [@@noalloc]
  external l : int -> int = "l_byte" "l" [@@untagged] [@@no_effects]
    [@@no_coeffects] [@@builtin] [@@noalloc]
  external m : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
    [@@no_effects] [@@no_coeffects] [@@builtin] [@@noalloc]
end
[%%expect.type {|
module type S =
  sig
    external j : int -> int = "j" [@@only_generative_effects] [@@builtin]
    external k : float -> float = "k_byte" "k" [@@unboxed] [@@no_coeffects]
      [@@no_effects] [@@builtin] [@@noalloc]
    external l : int -> int = "l_byte" "l" [@@untagged] [@@no_coeffects]
      [@@no_effects] [@@builtin] [@@noalloc]
    external m : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
      [@@no_coeffects] [@@no_effects] [@@builtin] [@@noalloc]
  end
|}]
