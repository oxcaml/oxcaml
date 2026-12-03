(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/type_equality_variant_rows.ml, an expect test. *)

(* The parameters and manifests of included type declarations must be equal,
   up to renaming of their type variables. *)

(* Type variables in constraints must have the same layouts. *)
module M : sig type 'a t constraint 'a = 'b list end =
  struct type 'a t constraint 'a = ('b : immediate) list end
[%%expect.error {|
File "_", line 1, characters 2-60:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t constraint 'a = 'b list end
       is not included in
         sig type 'a t constraint 'a = 'b list end
       Type declarations do not match:
         type 'a t constraint 'a = 'b list
       is not included in
         type 'a t constraint 'a = 'b list
       Their parameters differ:
       The type 'b list is not equal to the type 'b0 list
       because the layouts of their variables are different.
       The layout of 'b is immediate
         because of the definition of t at file "<phrase_0>", line 1, characters 9-56.
       The layout of 'b0 is value
         because of the definition of t at file "<phrase_0>", line 1, characters 15-48.
       File "<phrase_0>", line 1, characters 15-48: Expected declaration
       File "<phrase_0>", line 1, characters 9-56: Actual declaration
|}]


(* Packages must have the same module types. *)
module type S1 = sig val x : int end
[%%expect.type {|
module type S1 = sig val x : int end
|}]
module type S2 = sig end
[%%expect.type {|
module type S2 = sig end
|}]
module M : sig type t = (module S1) end = struct type t = (module S2) end
[%%expect.error {|
File "_", line 1, characters 42-73:
Error: Signature mismatch:
       Modules do not match:
         sig type t = (module S2) end
       is not included in
         sig type t = (module S1) end
       Type declarations do not match:
         type t = (module S2)
       is not included in
         type t = (module S1)
       The type (module S2) is not equal to the type (module S1)
       Modules do not match: S2 is not included in S1
       The value x is required but not provided
       File "<phrase_1>", line 1, characters 21-32: Expected declaration
       File "<phrase_3>", line 1, characters 15-35: Expected declaration
       File "<phrase_3>", line 1, characters 49-69: Actual declaration
|}]


(* Conjunctions must have the same types, in both directions. *)
module M : sig type 'a t = 'a constraint 'a = [< `A of int & string | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A of int | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-63:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A of int & string | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A of int | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A of int & string | `B ]
       Their parameters differ:
       The type [< `A of int | `B ] is not equal to the type
         [< `A of int & string | `B ]
       Types for tag `A are incompatible
       File "<phrase_4>", line 1, characters 15-74: Expected declaration
       File "<phrase_4>", line 1, characters 9-59: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end =
  struct type 'a t = 'a constraint 'a = [< `A of int & string | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-72:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = [< `A of int & string | `B ] end
       is not included in
         sig type 'a t = 'a constraint 'a = [< `A of int | `B ] end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = [< `A of int & string | `B ]
       is not included in
         type 'a t = 'a constraint 'a = [< `A of int | `B ]
       Their parameters differ:
       The type [< `A of int & string | `B ] is not equal to the type
         [< `A of int | `B ]
       Types for tag `A are incompatible
       File "<phrase_5>", line 1, characters 15-65: Expected declaration
       File "<phrase_5>", line 1, characters 9-68: Actual declaration
|}]


(* Absent tags must be absent on both sides. *)
module M : sig type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end =
  struct type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end
[%%expect.type {|
module M : sig type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b end
|}]


module M : sig type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end =
  struct type 'a t = 'a constraint 'a = [< `A | `B ] * [< `A | `B ] end
[%%expect.error {|
File "_", line 1, characters 2-71:
Error: Signature mismatch:
       Modules do not match:
         sig
           type 'a t = 'a
             constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
         end
       is not included in
         sig type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b end
       Type declarations do not match:
         type 'a t = 'a
           constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
       is not included in
         type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b
       Their parameters differ:
       The type [< `A | `B ] * [< `A | `B ] is not equal to the type
         ([< `A ] as 'a) * 'a
       The second variant type does not allow tag(s) `B
       File "<phrase_7>", line 1, characters 15-83: Expected declaration
       File "<phrase_7>", line 1, characters 9-67: Actual declaration
|}]


module M : sig type 'a t = 'a constraint 'a = [< `A | `B ] * [< `A | `B ] end =
  struct type 'a t = 'a constraint 'a = ([< `A | `B ] as 'b) * ([< `A] as 'b) end
[%%expect.error {|
File "_", line 1, characters 2-81:
Error: Signature mismatch:
       Modules do not match:
         sig type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b end
       is not included in
         sig
           type 'a t = 'a
             constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
         end
       Type declarations do not match:
         type 'a t = 'a constraint 'a = ([< `A ] as 'b) * 'b
       is not included in
         type 'a t = 'a
           constraint 'a = ([< `A | `B ] as 'b) * ([< `A | `B ] as 'c)
       Their parameters differ:
       The type ([< `A ] as 'a) * 'a is not equal to the type
         [< `A | `B ] * [< `A | `B ]
       The first variant type does not allow tag(s) `B
       File "<phrase_8>", line 1, characters 15-73: Expected declaration
       File "<phrase_8>", line 1, characters 9-77: Actual declaration
|}]

