(* TEST
   expect;
*)

(* Variance *)

type ab = [ `A | `B ]
type a  = [ `A ];;
[%%expect{|
type ab = [ `A | `B ]
type a = [ `A ]
|}]

(* [ptr] is invariant *)

let widen_ptr (x : a ptr) : ab ptr = (x :> ab ptr);;
[%%expect{|
Line 1, characters 37-50:
1 | let widen_ptr (x : a ptr) : ab ptr = (x :> ab ptr);;
                                         ^^^^^^^^^^^^^
Error: Type "a ptr" is not a subtype of "ab ptr"
       The first variant type does not allow tag(s) "`B"
|}]

let narrow_ptr (x : ab ptr) : a ptr = (x :> a ptr);;
[%%expect{|
Line 1, characters 38-50:
1 | let narrow_ptr (x : ab ptr) : a ptr = (x :> a ptr);;
                                          ^^^^^^^^^^^^
Error: Type "ab ptr" is not a subtype of "a ptr"
       The second variant type does not allow tag(s) "`B"
|}]

(* [ptr_imm] is covariant *)

let widen_ptr_imm (x : a ptr_imm) : ab ptr_imm = (x :> ab ptr_imm);;
[%%expect{|
val widen_ptr_imm : a ptr_imm -> ab ptr_imm = <fun>
|}]

let narrow_ptr_imm (x : ab ptr_imm) : a ptr_imm = (x :> a ptr_imm);;
[%%expect{|
Line 1, characters 50-66:
1 | let narrow_ptr_imm (x : ab ptr_imm) : a ptr_imm = (x :> a ptr_imm);;
                                                      ^^^^^^^^^^^^^^^^
Error: Type "ab ptr_imm" is not a subtype of "a ptr_imm"
       Type "ab" = "[ `A | `B ]" is not a subtype of "a" = "[ `A ]"
       The second variant type does not allow tag(s) "`B"
|}]

(*****************)
(* Mode crossing *)

(* The error messages give the precise kinds. *)
type 'a t : value_or_null & bits64 mod everything = 'a ptr
[%%expect{|
Line 1, characters 0-58:
1 | type 'a t : value_or_null & bits64 mod everything = 'a ptr
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a ptr" is
           value_or_null mod forkable unyielding many stateless with 'a
           & bits64 mod forkable unyielding many stateless with 'a
         because it is the primitive type ptr.
       But the kind of type "'a ptr" must be a subkind of
           value_or_null mod everything & bits64 mod everything
         because of the definition of t at line 1, characters 0-58.
|}]

type 'a t : value_or_null & bits64 mod everything = 'a ptr_imm
[%%expect{|
Line 1, characters 0-62:
1 | type 'a t : value_or_null & bits64 mod everything = 'a ptr_imm
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "'a ptr_imm" is
           value_or_null
             mod forkable unyielding many stateless immutable
             with 'a
           & bits64 mod forkable unyielding many stateless immutable with 'a
         because it is the primitive type ptr_imm.
       But the kind of type "'a ptr_imm" must be a subkind of
           value_or_null mod everything & bits64 mod everything
         because of the definition of t at line 1, characters 0-62.
|}]

(* Upper and lower bounds using an abstract type *)
type 'a ptr_kind :
  value_or_null & bits64 mod forkable unyielding many stateless with 'a
type 'a ptr_upper :
  value_or_null & bits64 mod forkable unyielding many stateless with 'a
  = 'a ptr
type 'a ptr_lower : value_or_null & bits64 mod everything with 'a ptr =
  'a ptr_kind
[%%expect{|
type 'a ptr_kind
  : value_or_null mod forkable unyielding many stateless with 'a
    & bits64 mod forkable unyielding many stateless with 'a
type 'a ptr_upper = 'a ptr
type 'a ptr_lower = 'a ptr_kind
|}]

type 'a ptr_imm_kind :
  value_or_null & bits64 mod forkable unyielding many stateless immutable
  with 'a
type 'a ptr_imm_upper :
  value_or_null & bits64 mod forkable unyielding many stateless immutable
  with 'a
  = 'a ptr_imm
type 'a ptr_imm_lower :
  value_or_null & bits64 mod everything with 'a ptr_imm = 'a ptr_imm_kind
[%%expect{|
type 'a ptr_imm_kind
  : value_or_null mod forkable unyielding many stateless immutable with 'a
    & bits64 mod forkable unyielding many stateless immutable with 'a
type 'a ptr_imm_upper = 'a ptr_imm
type 'a ptr_imm_lower = 'a ptr_imm_kind
|}]

(* Upper and lower bounds, phrased in terms of records *)
(* The [@@ local once] disables exactly the implied comonadic modalities. See
   [Typemode.address_modalities] for why. *)
type 'a mut = { mutable contents : 'a @@ local once }
type 'a imm = { contents : 'a }
[%%expect{|
type 'a mut = { mutable contents : 'a @@ local once; }
type 'a imm = { contents : 'a; }
|}]

type 'a ptr_kind : value_or_null & bits64 mod everything with 'a mut
type 'a ptr_upper : value_or_null & bits64 mod everything with 'a mut = 'a ptr
type 'a ptr_lower : value_or_null & bits64 mod everything with 'a ptr =
  'a ptr_kind
[%%expect{|
type 'a ptr_kind
  : value_or_null mod forkable unyielding many stateless with 'a
    & bits64 mod forkable unyielding many stateless with 'a
type 'a ptr_upper = 'a ptr
type 'a ptr_lower = 'a ptr_kind
|}]

type 'a ptr_imm_kind : value_or_null & bits64 mod everything with 'a imm
type 'a ptr_imm_upper : value_or_null & bits64 mod everything with 'a imm
  = 'a ptr_imm
type 'a ptr_imm_lower :
  value_or_null & bits64 mod everything with 'a ptr_imm = 'a ptr_imm_kind
[%%expect{|
type 'a ptr_imm_kind
  : value_or_null mod forkable unyielding many stateless immutable with 'a
    & bits64 mod forkable unyielding many stateless immutable with 'a
type 'a ptr_imm_upper = 'a ptr_imm
type 'a ptr_imm_lower = 'a ptr_imm_kind
|}]
