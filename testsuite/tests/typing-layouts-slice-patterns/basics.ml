(* TEST
   expect;
*)

(* Labels *)

(* Without type annotations, the labels are those of [slice] *)
let len s = s.#len
let ptr s = s.#ptr
[%%expect{|
val len : ('a : any). 'a slice -> nativeint_u = <fun>
val ptr : ('a : any). 'a slice -> 'a ptr = <fun>
|}]

(* Slices cannot be created with the labels *)
let bad ptr len : 'a slice = #{ ptr; len }
[%%expect{|
Line 1, characters 29-42:
1 | let bad ptr len : 'a slice = #{ ptr; len }
                                 ^^^^^^^^^^^^^
Error: Cannot create values of the private type "'a slice"
|}]

(* Variance *)

type ab = [ `A | `B ]
type a  = [ `A ];;
[%%expect{|
type ab = [ `A | `B ]
type a = [ `A ]
|}]

(* [slice] is invariant *)

let widen_slice (x : a slice) : ab slice = (x :> ab slice);;
[%%expect{|
Line 1, characters 43-58:
1 | let widen_slice (x : a slice) : ab slice = (x :> ab slice);;
                                               ^^^^^^^^^^^^^^^
Error: Type "a slice" is not a subtype of "ab slice"
       The first variant type does not allow tag(s) "`B"
|}]

let narrow_slice (x : ab slice) : a slice = (x :> a slice);;
[%%expect{|
Line 1, characters 44-58:
1 | let narrow_slice (x : ab slice) : a slice = (x :> a slice);;
                                                ^^^^^^^^^^^^^^
Error: Type "ab slice" is not a subtype of "a slice"
       The second variant type does not allow tag(s) "`B"
|}]

(* [slice_imm] is covariant *)

let widen_slice_imm (x : a slice_imm) : ab slice_imm = (x :> ab slice_imm);;
[%%expect{|
val widen_slice_imm : a slice_imm -> ab slice_imm = <fun>
|}]

let narrow_slice_imm (x : ab slice_imm) : a slice_imm = (x :> a slice_imm);;
[%%expect{|
Line 1, characters 56-74:
1 | let narrow_slice_imm (x : ab slice_imm) : a slice_imm = (x :> a slice_imm);;
                                                            ^^^^^^^^^^^^^^^^^^
Error: Type "ab slice_imm" is not a subtype of "a slice_imm"
       Type "ab" = "[ `A | `B ]" is not a subtype of "a" = "[ `A ]"
       The second variant type does not allow tag(s) "`B"
|}]

(*********)
(* Kinds *)

(* Slices are private unboxed records *)
type ('a : any) t = 'a slice = private #{ ptr : 'a ptr; len : nativeint_u }
type ('a : any) t_imm =
  'a slice_imm = private #{ ptr : 'a ptr_imm; len : nativeint_u }
[%%expect{|
type ('a : any) t = 'a slice = private #{ ptr : 'a ptr; len : nativeint_u; }
type ('a : any) t_imm =
  'a slice_imm = private #{
  ptr : 'a ptr_imm;
  len : nativeint_u;
}
|}]

(* Slices have the same kinds as the corresponding records *)
type 'a slice_rec = private #{ ptr : 'a ptr; len : nativeint_u }
type 'a slice_upper :
  (value_or_null & bits64) & word mod everything with 'a slice_rec = 'a slice
type 'a slice_lower :
  (value_or_null & bits64) & word mod everything with 'a slice = 'a slice_rec
[%%expect{|
type 'a slice_rec = private #{ ptr : 'a ptr; len : nativeint_u; }
type 'a slice_upper = 'a slice
type 'a slice_lower = 'a slice_rec
|}]

type 'a slice_imm_rec = private #{ ptr : 'a ptr_imm; len : nativeint_u }
type 'a slice_imm_upper :
  (value_or_null & bits64) & word mod everything with 'a slice_imm_rec
  = 'a slice_imm
type 'a slice_imm_lower :
  (value_or_null & bits64) & word mod everything with 'a slice_imm
  = 'a slice_imm_rec
[%%expect{|
type 'a slice_imm_rec = private #{ ptr : 'a ptr_imm; len : nativeint_u; }
type 'a slice_imm_upper = 'a slice_imm
type 'a slice_imm_lower = 'a slice_imm_rec
|}]
