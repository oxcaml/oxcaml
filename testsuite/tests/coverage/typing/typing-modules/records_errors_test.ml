(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-modules/records_errors_test.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

module Not_a_swap: sig
  type t = A: { x:'a; a:'a; b:'b; y:'b} -> t
end = struct
  type t = A: { y:'a; a:'a; b:'b; x:'b} -> t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : { y : 'a; a : 'a; b : 'b; x : 'b; } -> t end
       is not included in
         sig type t = A : { x : 'a; a : 'a; b : 'b; y : 'b; } -> t end
       Type declarations do not match:
         type t = A : { y : 'a; a : 'a; b : 'b; x : 'b; } -> t
       is not included in
         type t = A : { x : 'a; a : 'a; b : 'b; y : 'b; } -> t
       Constructors do not match:
         A : { y : 'a; a : 'a; b : 'b; x : 'b; } -> t
       is not the same as:
         A : { x : 'a; a : 'a; b : 'b; y : 'b; } -> t
       1. Fields have different names, y and x.
       4. Fields have different names, x and y.
       File "<phrase_0>", line 1, characters 2-44: Expected declaration
       File "<phrase_0>", line 3, characters 2-44: Actual declaration
|}]


module Not_a_move: sig
  type t = A: { a:'a; b:'b; x:'b} -> t
end = struct
  type t = A: { x:'a; a:'a; b:'b} -> t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : { x : 'a; a : 'a; b : 'b; } -> t end
       is not included in
         sig type t = A : { a : 'a; b : 'b; x : 'b; } -> t end
       Type declarations do not match:
         type t = A : { x : 'a; a : 'a; b : 'b; } -> t
       is not included in
         type t = A : { a : 'a; b : 'b; x : 'b; } -> t
       Constructors do not match:
         A : { x : 'a; a : 'a; b : 'b; } -> t
       is not the same as:
         A : { a : 'a; b : 'b; x : 'b; } -> t
       1. An extra field, x, is provided in the first declaration.
       3. A field, x, is missing in the first declaration.
       File "<phrase_1>", line 1, characters 2-38: Expected declaration
       File "<phrase_1>", line 3, characters 2-38: Actual declaration
|}]



module Move: sig
  type t = A: { a:'a; b:'b; x:'b} -> t
end = struct
  type t = A: { x:'b; a:'a; b:'b} -> t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : { x : 'b; a : 'a; b : 'b; } -> t end
       is not included in
         sig type t = A : { a : 'a; b : 'b; x : 'b; } -> t end
       Type declarations do not match:
         type t = A : { x : 'b; a : 'a; b : 'b; } -> t
       is not included in
         type t = A : { a : 'a; b : 'b; x : 'b; } -> t
       Constructors do not match:
         A : { x : 'b; a : 'a; b : 'b; } -> t
       is not the same as:
         A : { a : 'a; b : 'b; x : 'b; } -> t
       Field x has been moved from position 3 to 1.
       File "<phrase_2>", line 1, characters 2-38: Expected declaration
       File "<phrase_2>", line 3, characters 2-38: Actual declaration
|}]



