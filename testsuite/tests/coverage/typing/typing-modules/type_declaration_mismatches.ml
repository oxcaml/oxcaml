(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/type_declaration_mismatches.ml, an expect test. *)

(* Mismatches between type declarations in signatures. *)

(* A private unboxed record can't implement a public one. *)
module P : sig type t = #{ x : int } end = struct
  type t = private #{ x : int }
end
[%%expect.error {|
File "_", lines 1-2, characters 43-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private #{ x : int; } end
       is not included in
         sig type t = #{ x : int; } end
       Type declarations do not match:
         type t = private #{ x : int; }
       is not included in
         type t = #{ x : int; }
       A private unboxed record constructor would be revealed.
       File "<phrase_0>", line 1, characters 15-36: Expected declaration
       File "<phrase_0>", line 1, characters 2-31: Actual declaration
|}]


(* [@@unsafe_allow_any_mode_crossing] must agree. *)
module Q : sig type t = { x : int } end = struct
  type t = { x : int } [@@unsafe_allow_any_mode_crossing]
end
[%%expect.error {|
File "_", lines 1-2, characters 42-3:
Error: Signature mismatch:
       Modules do not match:
         sig
           type t : value non_float = { x : int; }
           [@@unsafe_allow_any_mode_crossing]
         end
       is not included in
         sig type t = { x : int; } end
       Type declarations do not match:
         type t : value non_float = { x : int; }
       [@@unsafe_allow_any_mode_crossing]
       is not included in
         type t = { x : int; }
       They have different unsafe mode crossing behavior:
       the first has [@@unsafe_allow_any_mode_crossing], but the second does not
       File "<phrase_1>", line 1, characters 15-35: Expected declaration
       File "<phrase_1>", line 1, characters 2-57: Actual declaration
|}]


(* An extension constructor extends the same type in both. *)
module S : sig type a = .. type b = .. type a += X end = struct
  type a = .. type b = .. type b += X
end
[%%expect.error {|
File "_", lines 1-2, characters 57-3:
Error: Signature mismatch:
       Modules do not match:
         sig type a = .. type b = .. type b += X end
       is not included in
         sig type a = .. type b = .. type a += X end
       Extension declarations do not match:
         type b += X
       is not included in
         type a += X
       Constructors do not match:
         X
       is not the same as:
         X
       The type b is not equal to the type a
       File "<phrase_2>", line 1, characters 49-50: Expected declaration
       File "<phrase_2>", line 1, characters 36-37: Actual declaration
|}]


(* The tags of private polymorphic variants agree on their arguments. *)
module T : sig type t = private [< `A of int | `B ] end = struct
  type t = private [< `A | `B > `A ]
end
[%%expect.error {|
File "_", lines 1-2, characters 58-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A | `B > `A ] end
       is not included in
         sig type t = private [< `A of int | `B ] end
       Type declarations do not match:
         type t = private [< `A | `B > `A ]
       is not included in
         type t = private [< `A of int | `B ]
       Types for tag `A are incompatible
       File "<phrase_3>", line 1, characters 15-51: Expected declaration
       File "<phrase_3>", line 1, characters 2-36: Actual declaration
|}]


(* A closed private row only has the tags of the expected one, and has at
   least those that the expected one is sure to have. *)
(* CR-someday: these two messages are wrong: they swap the first and the
   second declaration. *)
module V : sig type t = private [< `B ] end = struct
  type t = private [< `A | `B ]
end
[%%expect.error {|
File "_", lines 1-2, characters 46-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `A | `B ] end
       is not included in
         sig type t = private [< `B ] end
       Type declarations do not match:
         type t = private [< `A | `B ]
       is not included in
         type t = private [< `B ]
       The constructor A is only present in the second declaration.
       File "<phrase_4>", line 1, characters 15-39: Expected declaration
       File "<phrase_4>", line 1, characters 2-31: Actual declaration
|}]


module W : sig type t = private [> `A ] end = struct
  type t = private [< `B ]
end
[%%expect.error {|
File "_", lines 1-2, characters 46-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = private [< `B ] end
       is not included in
         sig type t = private [> `A ] end
       Type declarations do not match:
         type t = private [< `B ]
       is not included in
         type t = private [> `A ]
       The constructor A is only present in the first declaration.
       File "<phrase_5>", line 1, characters 15-39: Expected declaration
       File "<phrase_5>", line 1, characters 2-26: Actual declaration
|}]


(* A variant with a constructor represented as a null pointer has another
   representation than a normal variant. *)
module M : sig type 'a t = Null | This of 'a end = struct
  type 'a t = Null | This of 'a [@@or_null]
end
[%%expect.error {|
File "_", lines 1-2, characters 51-3:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = Null | This of 'a [@@or_null] end
       is not included in
         sig type 'a t = Null | This of 'a end
       Type declarations do not match:
         type 'a t = Null | This of 'a [@@or_null]
       is not included in
         type 'a t = Null | This of 'a
       Their internal representations differ:
       the first declaration has a constructor represented as a null pointer.
       Hint: add [@@or_null] or [@@or_null_reexport].
       File "<phrase_6>", line 1, characters 15-44: Expected declaration
       File "<phrase_6>", line 1, characters 2-43: Actual declaration
|}]


(* The representation of a record with a field of layout [any] isn't known,
   so a record whose representation is fixed isn't included in it. *)
module M : sig type t : any type r = { x : t } end = struct
  type t = int type r = { x : t }
end
[%%expect.error {|
File "_", lines 1-2, characters 53-3:
Error: Signature mismatch:
       Modules do not match:
         sig type t = int type r = { x : t; } end
       is not included in
         sig type t : any type r = { x : t; } end
       Type declarations do not match:
         type r = { x : t; }
       is not included in
         type r = { x : t; }
       Their internal representations differ:
       the first declaration has a fixed representation while the other varies.
       File "<phrase_7>", line 1, characters 28-46: Expected declaration
       File "<phrase_7>", line 1, characters 15-33: Actual declaration
|}]


(* The representation of a record depends on what is known of the layouts
   of its fields when it is declared: here, [X.r] was declared with [X.a]
   abstract, and is compared with records declared knowing that [a] is
   [float] or [int]. *)
type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
[%%expect.type {|
type (_ : any, _ : any) eq = Refl : ('a : any). ('a, 'a) eq
|}]
module type S = sig type a type r = { x : a; y : a } end
[%%expect.type {|
module type S = sig type a type r = { x : a; y : a; } end
|}]
let f (type a) (module X : S with type a = a) (Refl : (a, float) eq) =
  let module M : sig type r = { x : float; y : float } end = X in ()
[%%expect.error {|
File "_", line 1, characters 61-62:
Error: Signature mismatch:
       Modules do not match:
         sig type a = a type r = X.r = { x : a; y : a; } end
       is not included in
         sig type r = { x : float; y : float; } end
       Type declarations do not match:
         type r = X.r = { x : a; y : a; }
       is not included in
         type r = { x : float; y : float; }
       Their internal representations differ:
       the second declaration uses unboxed float representation.
       File "<phrase_10>", line 1, characters 21-54: Expected declaration
       File "<phrase_9>", line 1, characters 27-52: Actual declaration
|}]


module type S = sig type a : any type r = #{ x : a; y : int } end
[%%expect.type {|
module type S = sig type a : any type r = #{ x : a; y : int; } end
|}]
let f (type a : any) (module X : S with type a = a) (Refl : (a, int) eq) =
  let module M : sig type r = #{ x : int; y : int } end = X in ()
[%%expect.error {|
File "_", line 1, characters 58-59:
Error: Signature mismatch:
       Modules do not match:
         sig type a = a type r = X.r = #{ x : a; y : int; } end
       is not included in
         sig type r = #{ x : int; y : int; } end
       Type declarations do not match:
         type r = X.r = #{ x : a; y : int; }
       is not included in
         type r = #{ x : int; y : int; }
       Their internal representations differ:
       the second declaration has a fixed representation while the other varies.
       File "<phrase_12>", line 1, characters 21-51: Expected declaration
       File "<phrase_11>", line 1, characters 33-61: Actual declaration
|}]


module M : sig type a : any type r = #{ x : a; y : int } end = struct
  type a = int type r = #{ x : a; y : int }
end
[%%expect.error {|
File "_", lines 1-2, characters 63-3:
Error: Signature mismatch:
       Modules do not match:
         sig type a = int type r = #{ x : a; y : int; } end
       is not included in
         sig type a : any type r = #{ x : a; y : int; } end
       Type declarations do not match:
         type r = #{ x : a; y : int; }
       is not included in
         type r = #{ x : a; y : int; }
       Their internal representations differ:
       the first declaration has a fixed representation while the other varies.
       File "<phrase_13>", line 1, characters 28-56: Expected declaration
       File "<phrase_13>", line 1, characters 15-43: Actual declaration
|}]


module type S = sig type a : any type v = A of a end
[%%expect.type {|
module type S = sig type a : any type v = A of a end
|}]
let f (type a : any) (module X : S with type a = a) (Refl : (a, int) eq) =
  let module M : sig type v = A of int end = X in ()
[%%expect.error {|
File "_", line 1, characters 45-46:
Error: Signature mismatch:
       Modules do not match:
         sig type a = a type v = X.v = A of a end
       is not included in
         sig type v = A of int end
       Type declarations do not match:
         type v = X.v = A of a
       is not included in
         type v = A of int
       Constructors do not match:
         A of a
       is not the same as:
         A of int
       The second has a fixed representation and the first doesn't.
       Hint: Is there a type that has a representable layout in the second
         but has layout any in the first?
       File "<phrase_15>", line 1, characters 21-38: Expected declaration
       File "<phrase_14>", line 1, characters 33-48: Actual declaration
|}]


module type S = sig type a : any type r = { x : a } end
[%%expect.type {|
module type S = sig type a : any type r = { x : a; } end
|}]
let f (type a : any) (module X : S with type a = a) (Refl : (a, int) eq) =
  let module M : sig type r = { x : int } end = X in ()
[%%expect.error {|
File "_", line 1, characters 48-49:
Error: Signature mismatch:
       Modules do not match:
         sig type a = a type r = X.r = { x : a; } end
       is not included in
         sig type r = { x : int; } end
       Type declarations do not match:
         type r = X.r = { x : a; }
       is not included in
         type r = { x : int; }
       Their internal representations differ:
       the second declaration has a fixed representation while the other varies.
       File "<phrase_17>", line 1, characters 21-41: Expected declaration
       File "<phrase_16>", line 1, characters 33-51: Actual declaration
|}]

