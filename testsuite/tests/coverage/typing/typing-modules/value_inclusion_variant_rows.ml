(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/value_inclusion_variant_rows.ml, an expect test. *)

(* A value is included in a signature if its type is more general. For
   polymorphic variants, a tag that may be present can be made present or
   absent, but a tag's argument types must match, and a row can't be
   specialized differently in two places. *)

(* The argument of a possible tag must match the signature's. *)
module M : sig val f : [ `A of string ] -> unit end =
  struct let f : [< `A of int ] -> unit = fun _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-57:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `A of int ] -> unit end
       is not included in
         sig val f : [ `A of string ] -> unit end
       Values do not match:
         val f : [< `A of int ] -> unit
       is not included in
         val f : [ `A of string ] -> unit
       The type [ `A of int ] -> unit is not compatible with the type
         [ `A of string ] -> unit
       Types for tag `A are incompatible
       File "<phrase_0>", line 1, characters 15-47: Expected declaration
       File "<phrase_0>", line 1, characters 13-14: Actual declaration
|}]


module M : sig val f : [ `A ] -> unit end =
  struct let f : [ `A of int ] -> unit = fun _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-56:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [ `A of int ] -> unit end
       is not included in
         sig val f : [ `A ] -> unit end
       Values do not match:
         val f : [ `A of int ] -> unit
       is not included in
         val f : [ `A ] -> unit
       The type [ `A of int ] -> unit is not compatible with the type
         [ `A ] -> unit
       Types for tag `A are incompatible
       File "<phrase_1>", line 1, characters 15-37: Expected declaration
       File "<phrase_1>", line 1, characters 13-14: Actual declaration
|}]


(* A tag can't be both present and absent. *)
module M : sig val f : [ `A | `B ] -> unit end =
  struct let f (x : [< `A | `B ]) = ignore (x : [< `A ]) end
[%%expect.error {|
File "_", line 1, characters 2-60:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [< `A ] -> unit end
       is not included in
         sig val f : [ `A | `B ] -> unit end
       Values do not match:
         val f : [< `A ] -> unit
       is not included in
         val f : [ `A | `B ] -> unit
       The type [< `A ] -> unit is not compatible with the type
         [ `A | `B ] -> unit
       The first variant type does not allow tag(s) `B
       File "<phrase_2>", line 1, characters 15-42: Expected declaration
       File "<phrase_2>", line 1, characters 13-14: Actual declaration
|}]


module M : sig val f : ([< `A | `B ] as 'a) -> ([< `A ] as 'a) -> unit end =
  struct let f : [ `A | `B ] -> [ `A | `B ] -> unit = fun _ _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-71:
Error: Signature mismatch:
       Modules do not match:
         sig val f : [ `A | `B ] -> [ `A | `B ] -> unit end
       is not included in
         sig val f : ([< `A ] as 'a) -> 'a -> unit end
       Values do not match:
         val f : [ `A | `B ] -> [ `A | `B ] -> unit
       is not included in
         val f : ([< `A ] as 'a) -> 'a -> unit
       The type [ `A | `B ] -> [ `A | `B ] -> unit
       is not compatible with the type ([< `A ] as 'a) -> 'a -> unit
       The second variant type does not allow tag(s) `B
       File "<phrase_3>", line 1, characters 15-70: Expected declaration
       File "<phrase_3>", line 1, characters 13-14: Actual declaration
|}]


(* A row of the implementation can't be instantiated to two different rows of
   the signature. (The error message shows two rows that print the same.) *)
module M : sig val f : [< `A ] -> [< `A ] -> unit end =
  struct let f : ([< `A ] as 'a) -> 'a -> unit = fun _ _ -> () end
[%%expect.error {|
File "_", line 1, characters 2-66:
Error: Signature mismatch:
       Modules do not match:
         sig val f : ([< `A ] as 'a) -> 'a -> unit end
       is not included in
         sig val f : [< `A ] -> [< `A ] -> unit end
       Values do not match:
         val f : ([< `A ] as 'a) -> 'a -> unit
       is not included in
         val f : [< `A ] -> [< `A ] -> unit
       The type ([< `A ] as 'a) -> 'a -> unit is not compatible with the type
         [< `A ] -> [< `A ] -> unit
       Type [< `A ] is not compatible with type [< `A ]
       File "<phrase_4>", line 1, characters 15-49: Expected declaration
       File "<phrase_4>", line 1, characters 13-14: Actual declaration
|}]


(* A tag that may be present can be made absent. *)
module F (X : sig val f : [< `A | `B ] -> [< `A | `B ] -> unit end) :
  sig val f : ([< `A | `B ] as 'a) -> ([< `A ] as 'a) -> unit end = X
[%%expect.type {|
module F :
  functor (X : sig val f : [< `A | `B ] -> [< `A | `B ] -> unit end) ->
    sig val f : ([< `A ] as 'a) -> 'a -> unit end
|}]


(* A universally quantified row can't be specialized. *)
module M : sig val f : < m : 'r. ([< `A | `B > `A] as 'r) -> unit > -> unit end =
  struct let f (_ : < m : 'r. ([< `A | `B ] as 'r) -> unit >) = () end
[%%expect.error {|
File "_", line 1, characters 2-70:
Error: Signature mismatch:
       Modules do not match:
         sig val f : < m : 'a. ([< `A | `B ] as 'a) -> unit > -> unit end
       is not included in
         sig
           val f : < m : 'a. ([< `A | `B > `A ] as 'a) -> unit > -> unit
         end
       Values do not match:
         val f : < m : 'a. ([< `A | `B ] as 'a) -> unit > -> unit
       is not included in
         val f : < m : 'a. ([< `A | `B > `A ] as 'a) -> unit > -> unit
       The type < m : 'a. ([< `A | `B ] as 'a) -> unit > -> unit
       is not compatible with the type
         < m : 'b. ([< `A | `B > `A ] as 'b) -> unit > -> unit
       The tag `A is guaranteed to be present in the second variant type,
       but not in the first
       File "<phrase_6>", line 1, characters 15-75: Expected declaration
       File "<phrase_6>", line 1, characters 13-14: Actual declaration
|}]


(* Packages must have the same constraints. *)
module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
module M : sig val x : (module S with type t = int) option end =
  struct let x : (module S) option = None end
[%%expect.error {|
File "_", line 1, characters 2-45:
Error: Signature mismatch:
       Modules do not match:
         sig val x : (module S) option end
       is not included in
         sig val x : (module S with type t = int) option end
       Values do not match:
         val x : (module S) option
       is not included in
         val x : (module S with type t = int) option
       The type (module S) option is not compatible with the type
         (module S with type t = int) option
       Type (module S) is not compatible with type
         (module S with type t = int)
       File "<phrase_8>", line 1, characters 15-58: Expected declaration
       File "<phrase_8>", line 1, characters 13-14: Actual declaration
|}]

