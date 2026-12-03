(* TEST
    flags += "-extension mode_alpha -w -220";
    oxpect;
*)

(* From testsuite/tests/typing-modes/incl_modalities.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* include abstract module type is still not allowed *)
module type S = sig
  module type MT
  include MT @@ portable
end
[%%expect.error {|
File "_", line 2, characters 10-12:
Error: This module type is not a signature
|}]

(* submodule of abstract type is affected by the modality *)
module type MT
[%%expect.type {|
module type MT
|}]
module type S = sig
  module M : MT
end
module type S' = sig
  include S @@ portable
end
[%%expect.type {|
module type S' = sig module M : MT @@ portable end
|}]
