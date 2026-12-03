(* TEST
 readonly_files = "a.ml";
 flags = "-extension layouts_alpha";
 setup-ocamlc.byte-build-env;
 module = "a.ml";
 ocamlc.byte;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-err-msg/test.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

module type S1 = sig
  type ('a : void) t = 'a
end
[%%expect.type {|
module type S1 = sig type ('a : void) t = 'a end
|}]

module type S2 = S1
[%%expect.type {|
module type S2 = S1
|}]

module M : S2 = struct
  type 'a t = 'a
end
[%%expect.error {|
File "_", lines 1-2, characters 16-3:
Error: Signature mismatch:
       Modules do not match: sig type 'a t = 'a end is not included in S2
       Type declarations do not match:
         type 'a t = 'a
       is not included in
         type ('a : void) t = 'a
       The problem is in the kinds of a parameter:
       The layout of 'a is void
         because of the definition of t at file "<phrase_0>", line 1, characters 2-25.
       But the layout of 'a must be a value layout
         because of the definition of t at file "<phrase_2>", line 1, characters 2-16.
       File "<phrase_0>", line 1, characters 2-25: Expected declaration
       File "<phrase_2>", line 1, characters 2-16: Actual declaration
|}]
