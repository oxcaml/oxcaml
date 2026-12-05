(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/type_declaration_inclusion.ml, an expect test. *)

(* A constructor with an inline record doesn't match one with a tuple of
   arguments. *)
module M : sig type t = A of int end = struct type t = A of { x : int } end
[%%expect.error {|
File "_", line 1, characters 39-75:
Error: Signature mismatch:
       Modules do not match:
         sig type t = A of { x : int; } end
       is not included in
         sig type t = A of int end
       Type declarations do not match:
         type t = A of { x : int; }
       is not included in
         type t = A of int
       Constructors do not match:
         A of { x : int; }
       is not the same as:
         A of int
       The first uses inline records and the second doesn't.
       File "<phrase_0>", line 1, characters 15-32: Expected declaration
       File "<phrase_0>", line 1, characters 46-71: Actual declaration
|}]


(* Eliminating the parameter of [F] from [F(...).t = private X.u], where
   [X.u] is abstract, leaves a private type without a manifest. It is not
   equal to [int], and its privacy doesn't matter for that. *)
module F (X : sig type u end) = struct type t = private X.u end
[%%expect.type {|
module F : functor (X : sig type u end) -> sig type t = private X.u end
|}]
module N : sig type t = int end = F ((struct type u = int end : sig type u end))
[%%expect.error {|
File "_", line 1, characters 34-80:
Error: Signature mismatch:
       Modules do not match:
         sig type t end
       is not included in
         sig type t = int end
       Type declarations do not match: type t is not included in type t = int
       The type t is not equal to the type int
       File "<phrase_2>", line 1, characters 15-27: Expected declaration
       File "<phrase_1>", line 1, characters 39-59: Actual declaration
|}]


(* A private abbreviation of a closed object type includes the object type
   itself. *)
module M : sig type t = private < m : int > end =
  struct type t = < m : int > end
[%%expect.type {|
module M : sig type t = private < m : int > end
|}]


(* The mode crossing bounds given with [@@unsafe_allow_any_mode_crossing]
   must be equal, and are printed with their externality when it isn't the
   maximum, [internal]. *)
module M : sig
  type t : value mod contended external_ = { mutable x : int }
  [@@unsafe_allow_any_mode_crossing]
end = struct
  type t : value mod portable contended external_ = { mutable x : int }
  [@@unsafe_allow_any_mode_crossing]
end
[%%expect.error {|
File "_", lines 3-6, characters 6-3:
Error: Signature mismatch:
       ...
       Type declarations do not match:
         type t
           : value non_float mod portable contended external_ = {
           mutable x : int;
         }
       [@@unsafe_allow_any_mode_crossing]
       is not included in
         type t
           : value non_float mod contended external_ = {
           mutable x : int;
         }
       [@@unsafe_allow_any_mode_crossing]
       They have different unsafe mode crossing behavior:
       Both specify [@@unsafe_allow_any_mode_crossing], but their bounds are not equal
         the first has: mod portable contended external_ 
         but the second has: mod contended external_ 
       File "<phrase_4>", lines 1-2, characters 2-36: Expected declaration
       File "<phrase_4>", lines 4-5, characters 2-36: Actual declaration
|}]


(* Explaining a mismatch of functor parameters compares all the parameters
   again, here including a record type that matches. *)
module F : functor (X : sig type t = { x : int } end) (Y : sig end) -> sig end =
  functor (X : sig type t = { x : int } end) (Y : sig type u end) -> struct end
[%%expect.error {|
File "_", line 1, characters 10-79:
Error: Signature mismatch:
       Modules do not match:
         (X : $S1) (Y : $S2) -> ...
       is not included in
         (X : $T1) (Y : sig end) -> ...
       1. Module types $S1 and $T1 match
       2. Module types do not match:
            $S2 = sig type u end
          does not include
            sig end
          The type u is required but not provided
          File "<phrase_5>", line 1, characters 54-60: Expected declaration
|}]

