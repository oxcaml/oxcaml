(* TEST
 oxpect;
*)

module M1 : sig
  type t =
    | Foo of int * int
end = struct
  type t =
    | Foo of float * int
end;;
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = Foo of float * int end
       is not included in
         sig type t = Foo of int * int end
       Type declarations do not match:
         type t = Foo of float * int
       is not included in
         type t = Foo of int * int
       Constructors do not match:
         Foo of float * int
       is not the same as:
         Foo of int * int
       The type float is not equal to the type int
       File "<phrase_0>", lines 1-2, characters 2-22: Expected declaration
       File "<phrase_0>", lines 4-5, characters 2-24: Actual declaration
|}]
[%%expect.type {|
|}];;

module M2 : sig
  type t =
    | Foo of int * int
end = struct
  type t =
    | Foo of float
end;;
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
       File "<phrase_1>", lines 1-2, characters 2-22: Expected declaration
       File "<phrase_1>", lines 4-5, characters 2-18: Actual declaration
|}]
[%%expect.type {|
|}];;

module M3 : sig
  type t =
    | Foo of {x : int; y : int}
end = struct
  type t =
    | Foo of {x : float; y : int}
end;;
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
       File "<phrase_2>", lines 1-2, characters 2-31: Expected declaration
       File "<phrase_2>", lines 4-5, characters 2-33: Actual declaration
|}]
[%%expect.type {|
|}];;

module M4 : sig
  type t =
    | Foo of {x : int; y : int}
end = struct
  type t =
    | Foo of float
end;;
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
       File "<phrase_3>", lines 1-2, characters 2-31: Expected declaration
       File "<phrase_3>", lines 4-5, characters 2-18: Actual declaration
|}]
[%%expect.type {|
|}];;

module M5 : sig
  type 'a t =
    | Foo : int -> int t
end = struct
  type 'a t =
    | Foo of 'a
end;;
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
       File "<phrase_4>", lines 1-2, characters 2-24: Expected declaration
       File "<phrase_4>", lines 4-5, characters 2-15: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type ('a, 'b) t = A of 'a
end = struct
  type ('a, 'b) t = A of 'b
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('a, 'b) t = A of 'b end
       is not included in
         sig type ('a, 'b) t = A of 'a end
       Type declarations do not match:
         type ('a, 'b) t = A of 'b
       is not included in
         type ('a, 'b) t = A of 'a
       Constructors do not match:
         A of 'b
       is not the same as:
         A of 'a
       The type 'b is not equal to the type 'a
       File "<phrase_5>", line 1, characters 2-27: Expected declaration
       File "<phrase_5>", line 3, characters 2-27: Actual declaration
|}]
[%%expect.type {|
|}];;

module M : sig
  type ('a, 'b) t = A of 'a
end = struct
  type ('b, 'a) t = A of 'a
end;;
(* CR reisenberg: This error message change is unfortunate. But so
   is the original error message! Not quite sure what to do here. *)
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type ('b, 'a) t = A of 'a end
       is not included in
         sig type ('a, 'b) t = A of 'a end
       Type declarations do not match:
         type ('b, 'a) t = A of 'a
       is not included in
         type ('a, 'b) t = A of 'a
       Constructors do not match:
         A of 'b
       is not the same as:
         A of 'a
       The type 'b is not equal to the type 'a
       File "<phrase_6>", line 1, characters 2-27: Expected declaration
       File "<phrase_6>", line 3, characters 2-27: Actual declaration
|}]
[%%expect.type {|
|}];;



(** Random additions and deletions of constructors *)

module Addition : sig
  type t =
    | A
    | B
    | C
    | D
end = struct
  type t =
    | A
    | B
    | Beta
    | C
    | D
end
[%%expect.error {|
File "_", lines 6-13, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A | B | Beta | C | D end
       is not included in
         sig type t = A | B | C | D end
       Type declarations do not match:
         type t = A | B | Beta | C | D
       is not included in
         type t = A | B | C | D
       An extra constructor, Beta, is provided in the first declaration.
       File "<phrase_8>", lines 1-5, characters 2-7: Expected declaration
       File "<phrase_8>", lines 7-12, characters 2-7: Actual declaration
|}]
[%%expect.type {|
|}]


module Addition : sig
  type t =
    | A
    | B
    | C
    | D
end = struct
  type t =
    | A
    | B
    | D
end
[%%expect.error {|
File "_", lines 6-11, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A | B | D end
       is not included in
         sig type t = A | B | C | D end
       Type declarations do not match:
         type t = A | B | D
       is not included in
         type t = A | B | C | D
       A constructor, C, is missing in the first declaration.
       File "<phrase_9>", lines 1-5, characters 2-7: Expected declaration
       File "<phrase_9>", lines 7-10, characters 2-7: Actual declaration
|}]
[%%expect.type {|
|}]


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
       File "<phrase_10>", lines 1-8, characters 2-7: Expected declaration
       File "<phrase_10>", lines 10-18, characters 2-9: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_12>", lines 1-6, characters 2-7: Expected declaration
       File "<phrase_12>", lines 8-13, characters 2-7: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_13>", lines 1-7, characters 2-7: Expected declaration
       File "<phrase_13>", lines 9-15, characters 2-7: Actual declaration
|}]
[%%expect.type {|
|}]


module Imperfect_match: sig
  type t = A | B of int
end = struct
 type t = A | R | C of int | S | B of float
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A | R | C of int | S | B of float end
       is not included in
         sig type t = A | B of int end
       Type declarations do not match:
         type t = A | R | C of int | S | B of float
       is not included in
         type t = A | B of int
       2. An extra constructor, R, is provided in the first declaration.
       3. An extra constructor, C, is provided in the first declaration.
       4. An extra constructor, S, is provided in the first declaration.
       5. Constructors do not match:
         B of float
       is not the same as:
         B of int
       The type float is not equal to the type int
       File "<phrase_14>", line 1, characters 2-23: Expected declaration
       File "<phrase_14>", line 3, characters 1-43: Actual declaration
|}]
[%%expect.type {|
|}]

module Very_imperfect_match: sig
  type t = A | B of int
end = struct
 type t = A | R | C of float | S | D of int
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A | R | C of float | S | D of int end
       is not included in
         sig type t = A | B of int end
       Type declarations do not match:
         type t = A | R | C of float | S | D of int
       is not included in
         type t = A | B of int
       2. An extra constructor, R, is provided in the first declaration.
       3. An extra constructor, C, is provided in the first declaration.
       4. An extra constructor, S, is provided in the first declaration.
       5. Constructors have different names, D and B.
       File "<phrase_15>", line 1, characters 2-23: Expected declaration
       File "<phrase_15>", line 3, characters 1-43: Actual declaration
|}]
[%%expect.type {|
|}]
