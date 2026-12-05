(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/variant.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M : sig
  type t = Foo of int
end = struct
  type t = Foo : int -> t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo : int -> t end
       is not included in
         sig type t = Foo of int end
       Type declarations do not match:
         type t = Foo : int -> t
       is not included in
         type t = Foo of int
       Constructors do not match:
         Foo : int -> t
       is not the same as:
         Foo of int
       The first has explicit return type and the second doesn't.
       File "<phrase_0>", line 1, characters 2-21: Expected declaration
       File "<phrase_0>", line 3, characters 2-25: Actual declaration
|}]
