(* TEST
    flags += "-extension mode_alpha -w -220";
    flags += " -principal";
    oxpect;
*)

(* From testsuite/tests/typing-modes/md_modalities.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* works on Mty_ident as well *)
module type T = sig
  val foo : 'a -> 'a
end
[%%expect.type {|
module type T = sig val foo : 'a -> 'a end
|}]

module M : T = struct
  let (foo @ nonportable) x = x
end
[%%expect.type {|
module M : T
|}]

(* works for Mty_strenthen, and type check keeps working *)
module type S = sig @@ portable
  module M' : T with M
end
[%%expect.type {|
module type S = sig module M' : sig val foo : 'a -> 'a @@ portable end end
|}]
