(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/variants_errors_test.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module M2 : sig
  type t =
    | Foo of int * int
end = struct
  type t =
    | Foo of float
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo of float end
       is not included in
         sig type t = Foo of int * int end
       Type declarations do not match:
         type t = Foo of float
       is not included in
         type t = Foo of int * int
       Constructors do not match:
         Foo of float
       is not the same as:
         Foo of int * int
       They have different arities.
       File "<phrase_0>", lines 1-2, characters 2-22: Expected declaration
       File "<phrase_0>", lines 4-5, characters 2-18: Actual declaration
|}]
;;

module M3 : sig
  type t =
    | Foo of {x : int; y : int}
end = struct
  type t =
    | Foo of {x : float; y : int}
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo of { x : float; y : int; } end
       is not included in
         sig type t = Foo of { x : int; y : int; } end
       Type declarations do not match:
         type t = Foo of { x : float; y : int; }
       is not included in
         type t = Foo of { x : int; y : int; }
       Constructors do not match:
         Foo of { x : float; y : int; }
       is not the same as:
         Foo of { x : int; y : int; }
       Fields do not match:
         x : float;
       is not the same as:
         x : int;
       The type float is not equal to the type int
       File "<phrase_1>", lines 1-2, characters 2-31: Expected declaration
       File "<phrase_1>", lines 4-5, characters 2-33: Actual declaration
|}]
;;

module M4 : sig
  type t =
    | Foo of {x : int; y : int}
end = struct
  type t =
    | Foo of float
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo of float end
       is not included in
         sig type t = Foo of { x : int; y : int; } end
       Type declarations do not match:
         type t = Foo of float
       is not included in
         type t = Foo of { x : int; y : int; }
       Constructors do not match:
         Foo of float
       is not the same as:
         Foo of { x : int; y : int; }
       The second uses inline records and the first doesn't.
       File "<phrase_2>", lines 1-2, characters 2-31: Expected declaration
       File "<phrase_2>", lines 4-5, characters 2-18: Actual declaration
|}]
;;

module M5 : sig
  type 'a t =
    | Foo : int -> int t
end = struct
  type 'a t =
    | Foo of 'a
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Foo of 'a end
       is not included in
         sig type 'a t = Foo : int -> int t end
       Type declarations do not match:
         type 'a t = Foo of 'a
       is not included in
         type 'a t = Foo : int -> int t
       Constructors do not match:
         Foo of 'a
       is not the same as:
         Foo : int -> int t
       The second has explicit return type and the first doesn't.
       File "<phrase_3>", lines 1-2, characters 2-24: Expected declaration
       File "<phrase_3>", lines 4-5, characters 2-15: Actual declaration
|}]
;;

module Multi: sig
  type t =
    | A
    | B
    | C
    | D
    | E
    | F
    | G
end = struct
  type t =
    | A
    | B
    | Beta
    | C
    | D
    | F
    | G
    | Phi
end
[%%expect.error {|
File "_", lines 9-19, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A | B | Beta | C | D | F | G | Phi end
       is not included in
         sig type t = A | B | C | D | E | F | G end
       Type declarations do not match:
         type t = A | B | Beta | C | D | F | G | Phi
       is not included in
         type t = A | B | C | D | E | F | G
       3. An extra constructor, Beta, is provided in the first declaration.
       5. A constructor, E, is missing in the first declaration.
       8. An extra constructor, Phi, is provided in the first declaration.
       File "<phrase_4>", lines 1-8, characters 2-7: Expected declaration
       File "<phrase_4>", lines 10-18, characters 2-9: Actual declaration
|}]




(** Swaps and moves *)

module Swap : sig
  type t =
    | A
    | E
    | C
    | D
    | B
end = struct
  type t =
    | Alpha
    | B
    | C
    | D
    | E
end
[%%expect.error {|
File "_", lines 7-14, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Alpha | B | C | D | E end
       is not included in
         sig type t = A | E | C | D | B end
       Type declarations do not match:
         type t = Alpha | B | C | D | E
       is not included in
         type t = A | E | C | D | B
       1. Constructors have different names, Alpha and A.
       2<->5. Constructors B and E have been swapped.
       File "<phrase_6>", lines 1-6, characters 2-7: Expected declaration
       File "<phrase_6>", lines 8-13, characters 2-7: Actual declaration
|}]



module Move: sig
  type t =
    | A of int
    | B
    | C
    | D
    | E
    | F
end = struct
  type t =
    | A of float
    | B
    | D
    | E
    | F
    | C
end
[%%expect.error {|
File "_", lines 8-16, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of float | B | D | E | F | C end
       is not included in
         sig type t = A of int | B | C | D | E | F end
       Type declarations do not match:
         type t = A of float | B | D | E | F | C
       is not included in
         type t = A of int | B | C | D | E | F
       1. Constructors do not match:
         A of float
       is not the same as:
         A of int
       The type float is not equal to the type int
       3->6. Constructor C has been moved from position 3 to 6.
       File "<phrase_7>", lines 1-7, characters 2-7: Expected declaration
       File "<phrase_7>", lines 9-15, characters 2-7: Actual declaration
|}]



