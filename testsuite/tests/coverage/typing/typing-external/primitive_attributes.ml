(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/primitive_attributes.ml, an expect test. *)

(* The attributes of an external declaration are checked for consistency, and
   printed back in the signature. *)

(* [@layout_poly] is only meaningful for built-in ([%]) primitives. *)
external f : ('a : any). 'a -> 'a = "caml_f" [@@layout_poly]
[%%expect.error {|
File "_", line 1, characters 0-60:
Error: Attribute [@layout_poly] can only be used on built-in primitives.
|}]


(* A primitive can't have both no effects and only generative effects. *)
external f : int -> int = "caml_f" [@@no_effects] [@@only_generative_effects]
[%%expect.error {|
File "_", line 1, characters 0-77:
Error: At most one of [@no_effects] and [@only_generative_effects] can be specified.
|}]


(* A primitive that doesn't allocate has no generative effects. *)
external f : int -> int = "caml_f" [@@noalloc] [@@only_generative_effects]
[%%expect.error {|
File "_", line 1, characters 0-74:
Error: Cannot use [@@no_generative_effects] in conjunction with [@@noalloc].
|}]


(* Each attribute is printed back. (In signatures, as the toplevel can't
   link C stubs that don't exist.) *)
module type S = sig
  external f : int -> int = "caml_f" [@@only_generative_effects]
  external g : int -> int = "caml_g" [@@no_effects] [@@no_coeffects]
    [@@builtin]
end
[%%expect.type {|
module type S =
  sig
    external f : int -> int = "caml_f" [@@only_generative_effects]
    external g : int -> int = "caml_g" [@@no_coeffects] [@@no_effects]
      [@@builtin]
  end
|}]


(* When every argument and the result are untagged, the attribute is printed
   once for the whole declaration; otherwise it is printed on each untagged
   argument. *)
module type S = sig
  external f : (int[@untagged]) -> (int[@untagged]) = "caml_f_byte" "caml_f"
  external g : (int[@untagged]) -> int = "caml_g_byte" "caml_g"
end
[%%expect.type {|
module type S =
  sig
    external f : int -> int = "caml_f_byte" "caml_f" [@@untagged]
    external g : (int [@untagged]) -> int = "caml_g_byte" "caml_g"
  end
|}]

