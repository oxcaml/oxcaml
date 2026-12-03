(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/package_constraint_kinds.ml, an expect test. *)

(* A [with type] constraint in a package type is checked against the kind of
   the type it constrains. *)

(* Any type satisfies [any]. *)
module type S_any = sig type t : any end
[%%expect.type {|
module type S_any = sig type t : any end
|}]
type p_any = (module S_any with type t = int)
[%%expect.type {|
type p_any = (module S_any with type t = int)
|}]


(* The kind of [t] has a with-bound on an abstract type. [int] is
   [immutable_data], so it satisfies [immutable_data with u]; [int ref] is
   mutable and doesn't. *)
module type S_with = sig type u type t : immutable_data with u end
[%%expect.type {|
module type S_with = sig type u type t : immutable_data with u end
|}]
type p_with = (module S_with with type t = int)
[%%expect.type {|
type p_with = (module S_with with type t = int)
|}]

type p_with_ref = (module S_with with type t = int ref)
[%%expect.error {|
File "_", line 1, characters 26-54:
Error: In this with constraint, the new definition of t
       does not match its original definition in the constrained signature:
       Type declarations do not match:
         type t = int ref
       is not included in
         type t : immutable_data with u
       The kind of the first is mutable_data.
       But the kind of the first must be a subkind of immutable_data with u
         because of the definition of t at file "<phrase_2>", line 1, characters 32-62.
       File "<phrase_2>", line 1, characters 32-62: Expected declaration
       File "<phrase_4>", line 1, characters 26-54: Actual declaration
|}]

