(* TEST
 oxpect;
*)

module M1 : sig
  type t = {f0 : unit * unit * unit * int * unit * unit * unit;
            f1 : unit * unit * unit * int * unit * unit * unit}
end = struct
  type t = {f0 : unit * unit * unit * float* unit * unit * unit;
            f1 : unit * unit * unit * string * unit * unit * unit}
end;;
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = {
             f0 : unit * unit * unit * float * unit * unit * unit;
             f1 : unit * unit * unit * string * unit * unit * unit;
           }
         end
       is not included in
         sig
           type t = {
             f0 : unit * unit * unit * int * unit * unit * unit;
             f1 : unit * unit * unit * int * unit * unit * unit;
           }
         end
       Type declarations do not match:
         type t = {
           f0 : unit * unit * unit * float * unit * unit * unit;
           f1 : unit * unit * unit * string * unit * unit * unit;
         }
       is not included in
         type t = {
           f0 : unit * unit * unit * int * unit * unit * unit;
           f1 : unit * unit * unit * int * unit * unit * unit;
         }
       1. Fields do not match:
         f0 : unit * unit * unit * float * unit * unit * unit;
       is not the same as:
         f0 : unit * unit * unit * int * unit * unit * unit;
       The type unit * unit * unit * float * unit * unit * unit
       is not equal to the type unit * unit * unit * int * unit * unit * unit
       Type float is not equal to type int
       2. Fields do not match:
         f1 : unit * unit * unit * string * unit * unit * unit;
       is not the same as:
         f1 : unit * unit * unit * int * unit * unit * unit;
       The type unit * unit * unit * string * unit * unit * unit
       is not equal to the type unit * unit * unit * int * unit * unit * unit
       Type string is not equal to type int
       File "<phrase_0>", lines 1-2, characters 2-63: Expected declaration
       File "<phrase_0>", lines 4-5, characters 2-66: Actual declaration
|}]
[%%expect.type {|
|}];;


module M2 : sig
  type t = {mutable f0 : unit * unit * unit * int * unit * unit * unit;
            f1 : unit * unit * unit * int * unit * unit * unit}
end = struct
  type t = {f0 : unit * unit * unit * float* unit * unit * unit;
            f1 : unit * unit * unit * string * unit * unit * unit}
end;;
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = {
             f0 : unit * unit * unit * float * unit * unit * unit;
             f1 : unit * unit * unit * string * unit * unit * unit;
           }
         end
       is not included in
         sig
           type t = {
             mutable f0 : unit * unit * unit * int * unit * unit * unit;
             f1 : unit * unit * unit * int * unit * unit * unit;
           }
         end
       Type declarations do not match:
         type t = {
           f0 : unit * unit * unit * float * unit * unit * unit;
           f1 : unit * unit * unit * string * unit * unit * unit;
         }
       is not included in
         type t = {
           mutable f0 : unit * unit * unit * int * unit * unit * unit;
           f1 : unit * unit * unit * int * unit * unit * unit;
         }
       1. Fields do not match:
         f0 : unit * unit * unit * float * unit * unit * unit;
       is not the same as:
         mutable f0 : unit * unit * unit * int * unit * unit * unit;
       The second is mutable and the first is not.
       2. Fields do not match:
         f1 : unit * unit * unit * string * unit * unit * unit;
       is not the same as:
         f1 : unit * unit * unit * int * unit * unit * unit;
       The type unit * unit * unit * string * unit * unit * unit
       is not equal to the type unit * unit * unit * int * unit * unit * unit
       Type string is not equal to type int
       File "<phrase_1>", lines 1-2, characters 2-63: Expected declaration
       File "<phrase_1>", lines 4-5, characters 2-66: Actual declaration
|}]
[%%expect.type {|
|}];;

module M3 : sig
  type t = {f0 : unit}
end = struct
  type t = {f1 : unit}
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { f1 : unit; } end
       is not included in
         sig type t = { f0 : unit; } end
       Type declarations do not match:
         type t = { f1 : unit; }
       is not included in
         type t = { f0 : unit; }
       Fields have different names, f1 and f0.
       File "<phrase_2>", line 1, characters 2-22: Expected declaration
       File "<phrase_2>", line 3, characters 2-22: Actual declaration
|}]
[%%expect.type {|
|}];;

module M4 : sig
  type t = {f0 : unit; f1 : unit}
end = struct
  type t = {f0 : unit}
end;;
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { f0 : unit; } end
       is not included in
         sig type t = { f0 : unit; f1 : unit; } end
       Type declarations do not match:
         type t = { f0 : unit; }
       is not included in
         type t = { f0 : unit; f1 : unit; }
       A field, f1, is missing in the first declaration.
       File "<phrase_3>", line 1, characters 2-33: Expected declaration
       File "<phrase_3>", line 3, characters 2-22: Actual declaration
|}]
[%%expect.type {|
|}];;


(** Random additions and deletions of fields *)

module Addition : sig
  type t = {a : unit; b : unit; c : unit; d : unit}
end = struct
  type t = {a : unit; b : unit; beta : unit; c : unit; d: unit}
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = { a : unit; b : unit; beta : unit; c : unit; d : unit; }
         end
       is not included in
         sig type t = { a : unit; b : unit; c : unit; d : unit; } end
       Type declarations do not match:
         type t = { a : unit; b : unit; beta : unit; c : unit; d : unit; }
       is not included in
         type t = { a : unit; b : unit; c : unit; d : unit; }
       An extra field, beta, is provided in the first declaration.
       File "<phrase_5>", line 1, characters 2-51: Expected declaration
       File "<phrase_5>", line 3, characters 2-63: Actual declaration
|}]
[%%expect.type {|
|}]


module Deletion : sig
  type t = {a : unit; b : unit; c : unit; d : unit}
end = struct
  type t = {a : unit; c : unit; d : unit}
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = { a : unit; c : unit; d : unit; } end
       is not included in
         sig type t = { a : unit; b : unit; c : unit; d : unit; } end
       Type declarations do not match:
         type t = { a : unit; c : unit; d : unit; }
       is not included in
         type t = { a : unit; b : unit; c : unit; d : unit; }
       A field, b, is missing in the first declaration.
       File "<phrase_6>", line 1, characters 2-51: Expected declaration
       File "<phrase_6>", line 3, characters 2-41: Actual declaration
|}]
[%%expect.type {|
|}]


module Multi: sig
  type t = {
    a : unit;
    b : unit;
    c : unit;
    d : unit;
    e : unit;
    f : unit;
    g : unit
  }
end = struct
  type t = {
    a : unit;
    b : unit;
    beta: int;
    c : unit;
    d : unit;
    f : unit;
    g : unit;
    phi : unit;
  }
end

[%%expect.error {|
File "_", lines 10-21, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = {
             a : unit;
             b : unit;
             beta : int;
             c : unit;
             d : unit;
             f : unit;
             g : unit;
             phi : unit;
           }
         end
       is not included in
         sig
           type t = {
             a : unit;
             b : unit;
             c : unit;
             d : unit;
             e : unit;
             f : unit;
             g : unit;
           }
         end
       Type declarations do not match:
         type t = {
           a : unit;
           b : unit;
           beta : int;
           c : unit;
           d : unit;
           f : unit;
           g : unit;
           phi : unit;
         }
       is not included in
         type t = {
           a : unit;
           b : unit;
           c : unit;
           d : unit;
           e : unit;
           f : unit;
           g : unit;
         }
       3. An extra field, beta, is provided in the first declaration.
       5. A field, e, is missing in the first declaration.
       8. An extra field, phi, is provided in the first declaration.
       File "<phrase_7>", lines 1-9, characters 2-3: Expected declaration
       File "<phrase_7>", lines 11-20, characters 2-3: Actual declaration
|}]
[%%expect.type {|
|}]


(** Multiple errors *)

module M : sig
  type t = { a:int; e:int; c:int; d:int; b:int }
end = struct
  type t = { alpha:int; b:int; c:int; d:int; e:int }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = { alpha : int; b : int; c : int; d : int; e : int; }
         end
       is not included in
         sig type t = { a : int; e : int; c : int; d : int; b : int; } end
       Type declarations do not match:
         type t = { alpha : int; b : int; c : int; d : int; e : int; }
       is not included in
         type t = { a : int; e : int; c : int; d : int; b : int; }
       1. Fields have different names, alpha and a.
       2<->5. Fields b and e have been swapped.
       File "<phrase_9>", line 1, characters 2-48: Expected declaration
       File "<phrase_9>", line 3, characters 2-52: Actual declaration
|}]
[%%expect.type {|
|}]


module M: sig
  type t = { a:int; b:int; c:int; d:int; e:int; f:float }
end =
struct
  type t = { b:int; c:int; d:int; e:int; a:int; f:int }
end
[%%expect.error {|
File "_", lines 3-5, characters 0-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = { b : int; c : int; d : int; e : int; a : int; f : int; }
         end
       is not included in
         sig
           type t = {
             a : int;
             b : int;
             c : int;
             d : int;
             e : int;
             f : float;
           }
         end
       Type declarations do not match:
         type t = { b : int; c : int; d : int; e : int; a : int; f : int; }
       is not included in
         type t = { a : int; b : int; c : int; d : int; e : int; f : float; }
       1->5. Field a has been moved from position 1 to 5.
       6. Fields do not match:
         f : int;
       is not the same as:
         f : float;
       The type int is not equal to the type float
       File "<phrase_10>", line 1, characters 2-57: Expected declaration
       File "<phrase_10>", line 4, characters 2-55: Actual declaration
|}]
[%%expect.type {|
|}]

(** Existential types introduce equations that must be taken in account
    when diffing
*)


module Eq : sig
  type t = A: { a:'a; b:'b; x:'a } -> t
end = struct
  type t = A: { a:'a; b:'b; x:'x } -> t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : { a : 'a; b : 'b; x : 'x; } -> t end
       is not included in
         sig type t = A : { a : 'a; b : 'b; x : 'a; } -> t end
       Type declarations do not match:
         type t = A : { a : 'a; b : 'b; x : 'x; } -> t
       is not included in
         type t = A : { a : 'a; b : 'b; x : 'a; } -> t
       Constructors do not match:
         A : { a : 'a; b : 'b; x : 'x; } -> t
       is not the same as:
         A : { a : 'a; b : 'b; x : 'a; } -> t
       Fields do not match:
         x : 'x;
       is not the same as:
         x : 'a;
       The type 'x is not equal to the type 'a
       File "<phrase_12>", line 1, characters 2-39: Expected declaration
       File "<phrase_12>", line 3, characters 2-39: Actual declaration
|}]
[%%expect.type {|
|}]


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
       File "<phrase_13>", line 1, characters 2-44: Expected declaration
       File "<phrase_13>", line 3, characters 2-44: Actual declaration
|}]
[%%expect.type {|
|}]

module Swap: sig
  type t = A: { x:'a; a:'a; b:'b; y:'b} -> t
end = struct
  type t = A: { y:'b; a:'a; b:'b; x:'a} -> t
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A : { y : 'b; a : 'a; b : 'b; x : 'a; } -> t end
       is not included in
         sig type t = A : { x : 'a; a : 'a; b : 'b; y : 'b; } -> t end
       Type declarations do not match:
         type t = A : { y : 'b; a : 'a; b : 'b; x : 'a; } -> t
       is not included in
         type t = A : { x : 'a; a : 'a; b : 'b; y : 'b; } -> t
       Constructors do not match:
         A : { y : 'b; a : 'a; b : 'b; x : 'a; } -> t
       is not the same as:
         A : { x : 'a; a : 'a; b : 'b; y : 'b; } -> t
       Fields x and y have been swapped.
       File "<phrase_14>", line 1, characters 2-44: Expected declaration
       File "<phrase_14>", line 3, characters 2-44: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_15>", line 1, characters 2-38: Expected declaration
       File "<phrase_15>", line 3, characters 2-38: Actual declaration
|}]
[%%expect.type {|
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
       File "<phrase_16>", line 1, characters 2-38: Expected declaration
       File "<phrase_16>", line 3, characters 2-38: Actual declaration
|}]
[%%expect.type {|
|}]


module Imperfect_match: sig
  type t = { a:unit; b:int }
end = struct
 type t = { a:unit; r:unit; c:int; s:unit; b:float }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = { a : unit; r : unit; c : int; s : unit; b : float; }
         end
       is not included in
         sig type t = { a : unit; b : int; } end
       Type declarations do not match:
         type t = { a : unit; r : unit; c : int; s : unit; b : float; }
       is not included in
         type t = { a : unit; b : int; }
       2. An extra field, r, is provided in the first declaration.
       3. An extra field, c, is provided in the first declaration.
       4. An extra field, s, is provided in the first declaration.
       5. Fields do not match:
         b : float;
       is not the same as:
         b : int;
       The type float is not equal to the type int
       File "<phrase_17>", line 1, characters 2-28: Expected declaration
       File "<phrase_17>", line 3, characters 1-52: Actual declaration
|}]
[%%expect.type {|
|}]


module Very_imperfect_match: sig
  type t = { a:unit; b:int }
end = struct
 type t = { a:unit; r:unit; c:float; s:unit; d:int }
end
[%%expect.error {|
File "_", lines 2-4, characters 6-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t = { a : unit; r : unit; c : float; s : unit; d : int; }
         end
       is not included in
         sig type t = { a : unit; b : int; } end
       Type declarations do not match:
         type t = { a : unit; r : unit; c : float; s : unit; d : int; }
       is not included in
         type t = { a : unit; b : int; }
       2. An extra field, r, is provided in the first declaration.
       3. An extra field, c, is provided in the first declaration.
       4. An extra field, s, is provided in the first declaration.
       5. Fields have different names, d and b.
       File "<phrase_18>", line 1, characters 2-28: Expected declaration
       File "<phrase_18>", line 3, characters 1-52: Actual declaration
|}]
[%%expect.type {|
|}]
