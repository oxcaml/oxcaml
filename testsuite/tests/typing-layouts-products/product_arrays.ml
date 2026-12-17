(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 {
   expect;
 }
*)

(* Basic typing tests. Mainly we are checking that all array primitives reject
   illegally mixed tuples. *)

(* CR layouts v7.1: The PR with middle-end support for product arrays can move
   this test to beta. *)

(* CR layouts v7.1: Everywhere this file says "any" it should instead
   say any. This is caused by [any] meaning different things alpha and beta - we
   can fix it when we move this test to beta. *)

(* CR layouts v12: If we add void before killing the scannable/ignorable
   products distinction, we should test here that it's allowed in both. *)

(*******************************************************)
(* Test 1: Some allowed scannable product array types. *)
type t1 = #(int * bool option) array
type t2 = #(int * string) array
type t3 = #(string * int * int option) array

type t4 : immediate & value
type t4a = t4 array
type t5 : value & immediate
type t5a = t5 array
type t6 : value & immediate & value & immediate
type t6a = t6 array
[%%expect{|
type t1 = #(int * bool option) array
type t2 = #(int * string) array
type t3 = #(string * int * int option) array
type t4 : value non_pointer & value
type t4a = t4 array
type t5 : value & value non_pointer
type t5a = t5 array
type t6 : value & value non_pointer & value & value non_pointer
type t6a = t6 array
|}]

(*******************************************************)
(* Test 2: Some allowed ignorable product array types. *)
type t1 = #(int * int) array
type t2 = #(int * float#) array
type t3 = #(float# * int * int64_u * bool) array

type t4 : immediate & immediate
type t4a = t4 array
type t5 : immediate & float64
type t5a = t5 array
type t6 : bits64 & immediate & float64 & immediate
type t6a = t6 array
[%%expect{|
type t1 = #(int * int) array
type t2 = #(int * float#) array
type t3 = #(float# * int * int64_u * bool) array
type t4 : immediate & immediate
type t4a = t4 array
type t5 : value non_pointer & float64
type t5a = t5 array
type t6 : bits64 & value non_pointer & float64 & value non_pointer
type t6a = t6 array
|}]

(******************************************************************************)
(* Test 3: Some array types that are allowed even though you can't make them. *)
type t1 = #(float# * string) array
type t2 = #(string * int64_u) array
type t3 = #(string * int64_u * int) array
type t4 = #(int * int64_u * string) array

type t5 : value & float64
type t5a = t5 array
type t6 : bits64 & value
type t6a = t6 array
type t7 : value & bits64 & immediate
type t7a = t7 array
type t8 : immediate & bits64 & value
type t8a = t8 array

[%%expect{|
type t1 = #(float# * string) array
type t2 = #(string * int64_u) array
type t3 = #(string * int64_u * int) array
type t4 = #(int * int64_u * string) array
type t5 : value & float64
type t5a = t5 array
type t6 : bits64 & value
type t6a = t6 array
type t7 : value & bits64 & value non_pointer
type t7a = t7 array
type t8 : value non_pointer & bits64 & value
type t8a = t8 array
|}]

(*****************************)
(* Test 4: makearray_dynamic *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] make_vect : ('a : any mod separable) . int -> 'a -> 'a array =
  "%makearray_dynamic"

let f_scannable (x : #(int * float * string)) = make_vect 42 x

let f_ignorable (x : #(float# * int * int64_u * bool)) = make_vect 42 x
[%%expect{|
external make_vect : ('a : any separable). int -> 'a -> 'a array
  = "%makearray_dynamic" [@@layout_poly]
val f_scannable : #(int * float * string) -> #(int * float * string) array =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) -> #(float# * int * int64_u * bool) array =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#)) = make_vect 42 x
[%%expect{|
Line 1, characters 37-51:
1 | let f_bad (x : #(string * float#)) = make_vect 42 x
                                         ^^^^^^^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external make_scannable :
  int -> #(int * float * string) -> #(int * float * string) array =
  "%makearray_dynamic"
let make_scannable_app x = make_scannable x

external make_ignorable :
  int -> #(float# * int * int64_u * bool)
  -> #(float# * int * int64_u * bool) array =
  "%makearray_dynamic"
let make_ignorable_app x = make_ignorable x
[%%expect{|
external make_scannable :
  int -> #(int * float * string) -> #(int * float * string) array
  = "%makearray_dynamic"
val make_scannable_app :
  int -> #(int * float * string) -> #(int * float * string) array = <fun>
external make_ignorable :
  int ->
  #(float# * int * int64_u * bool) -> #(float# * int * int64_u * bool) array
  = "%makearray_dynamic"
val make_ignorable_app :
  int ->
  #(float# * int * int64_u * bool) -> #(float# * int * int64_u * bool) array =
  <fun>
|}]

external make_bad : int -> #(string * float#) -> #(string * float#) array =
  "%makearray_dynamic"
let make_bad_app x = make_bad x
[%%expect{|
external make_bad : int -> #(string * float#) -> #(string * float#) array
  = "%makearray_dynamic"
Line 3, characters 21-29:
3 | let make_bad_app x = make_bad x
                         ^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#)) = make_vect 42 x
[%%expect{|
Line 1, characters 36-50:
1 | let f_bad (x : #(int * int32x4#)) = make_vect 42 x
                                        ^^^^^^^^^^^^^^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external make_ignorable_with_vec :
  int -> #(int * int32x4#) -> #(int * int32x4#) array = "%makearray_dynamic"
let make_ignorable_with_vec_app x = make_ignorable_with_vec x
[%%expect{|
external make_ignorable_with_vec :
  int -> #(int * int32x4#) -> #(int * int32x4#) array = "%makearray_dynamic"
Line 3, characters 36-59:
3 | let make_ignorable_with_vec_app x = make_ignorable_with_vec x
                                        ^^^^^^^^^^^^^^^^^^^^^^^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(************************)
(* Test 5: array length *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] len : ('a : any mod separable) . 'a array -> int =
  "%array_length"

let f_scannable (x : #(int * float * string) array) = len x

let f_ignorable (x : #(float# * int * int64_u * bool) array) = len x
[%%expect{|
external len : ('a : any separable). 'a array -> int = "%array_length"
  [@@layout_poly]
val f_scannable : #(int * float * string) array -> int = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> int = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = len x
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = len x
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external len_scannable : #(int * float * string) array -> int = "%array_length"
let len_scannable_app x = len_scannable x

external len_ignorable : #(float# * int * int64_u * bool) array -> int =
  "%array_length"
let len_ignorable_app x = len_ignorable x
[%%expect{|
external len_scannable : #(int * float * string) array -> int
  = "%array_length"
val len_scannable_app : #(int * float * string) array -> int = <fun>
external len_ignorable : #(float# * int * int64_u * bool) array -> int
  = "%array_length"
val len_ignorable_app : #(float# * int * int64_u * bool) array -> int = <fun>
|}]

external len_bad : #(string * float#) array -> int = "%array_length"
let len_bad_app x = len_bad x
[%%expect{|
external len_bad : #(string * float#) array -> int = "%array_length"
Line 2, characters 28-29:
2 | let len_bad_app x = len_bad x
                                ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = len x
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = len x
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(* Nested products of 128-bit vectors are also rejected. *)
let f_bad_nested_vec (x : #(#(int32x4# * int32x4#) * int64_u) array) = len x
[%%expect{|
Line 1, characters 75-76:
1 | let f_bad_nested_vec (x : #(#(int32x4# * int32x4#) * int64_u) array) = len x
                                                                               ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

let f_bad_nested_vec2 (x : #(#(int32x4# * int32x4#) * #(int32x4# * int32x4#)) array) =
  len x
[%%expect{|
Line 2, characters 6-7:
2 |   len x
          ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external len_ignorable_with_vec :
  #(int * int32x4#) array -> int = "%array_length"
let len_ignorable_with_vec_app x = len_ignorable_with_vec x
[%%expect{|
external len_ignorable_with_vec : #(int * int32x4#) array -> int
  = "%array_length"
Line 3, characters 58-59:
3 | let len_ignorable_with_vec_app x = len_ignorable_with_vec x
                                                              ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(********************)
(* Test 6: safe get *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get : ('a : any mod separable) . 'a array -> int -> 'a =
  "%array_safe_get"

let f_scannable (x : #(int * float * string) array) = get x 42
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x 42
[%%expect{|
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x 42
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x 42
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> int -> #(int * float * string) =
  "%array_safe_get"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> int
  -> #(float# * int * int64_u * bool) =
  "%array_safe_get"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> int -> #(int * float * string)
  = "%array_safe_get"
val get_scannable_app :
  #(int * float * string) array -> int -> #(int * float * string) = <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) = "%array_safe_get"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad : #(string * float#) array -> int -> #(string * float#) =
  "%array_safe_get"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad : #(string * float#) array -> int -> #(string * float#)
  = "%array_safe_get"
Line 3, characters 30-31:
3 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x 42
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x 42
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) = "%array_safe_get"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) = "%array_safe_get"
Line 3, characters 60-61:
3 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(********************)
(* Test 7: safe set *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> int -> 'a -> unit = "%array_safe_set"

let f_scannable (x : #(int * float * string) array) = set x 42 #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x 42 #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

let f_bad (x : #(string * float#) array) = set x 42 #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x 42 #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> int -> #(int * float * string) -> unit =
  "%array_safe_set"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> int
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_safe_set"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array -> int -> #(int * float * string) -> unit
  = "%array_safe_set"
val set_scannable_app :
  #(int * float * string) array -> int -> #(int * float * string) -> unit =
  <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) -> unit = "%array_safe_set"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> int -> #(string * float#) -> unit =
  "%array_safe_set"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> int -> #(string * float#) -> unit
  = "%array_safe_set"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x 42 #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x 42 #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) -> unit =
  "%array_safe_set"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) -> unit
  = "%array_safe_set"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(**********************)
(* Test 8: unsafe get *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get : ('a : any mod separable) . 'a array -> int -> 'a =
  "%array_unsafe_get"

let f_scannable (x : #(int * float * string) array) = get x 42
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x 42
[%%expect{|
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x 42
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x 42
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> int -> #(int * float * string) =
  "%array_unsafe_get"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> int
  -> #(float# * int * int64_u * bool) =
  "%array_unsafe_get"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> int -> #(int * float * string)
  = "%array_unsafe_get"
val get_scannable_app :
  #(int * float * string) array -> int -> #(int * float * string) = <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) = "%array_unsafe_get"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad : #(string * float#) array -> int -> #(string * float#) =
  "%array_unsafe_get"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad : #(string * float#) array -> int -> #(string * float#)
  = "%array_unsafe_get"
Line 3, characters 30-31:
3 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x 42
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x 42
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) =
  "%array_unsafe_get"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) = "%array_unsafe_get"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(**********************)
(* Test 9: unsafe set *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> int -> 'a -> unit = "%array_unsafe_set"

let f_scannable (x : #(int * float * string) array) = set x 42 #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x 42 #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

let f_bad (x : #(string * float#) array) = set x 42 #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x 42 #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> int -> #(int * float * string) -> unit =
  "%array_unsafe_set"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> int
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_unsafe_set"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array -> int -> #(int * float * string) -> unit
  = "%array_unsafe_set"
val set_scannable_app :
  #(int * float * string) array -> int -> #(int * float * string) -> unit =
  <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) -> unit = "%array_unsafe_set"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> int -> #(string * float#) -> unit =
  "%array_unsafe_set"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> int -> #(string * float#) -> unit
  = "%array_unsafe_set"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x 42 #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x 42 #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) -> unit =
  "%array_unsafe_set"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) -> unit
  = "%array_unsafe_set"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(***************************************)
(* Test 10: safe get indexed by int64_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get : ('a : any mod separable) . 'a array -> int64_u -> 'a =
  "%array_safe_get_indexed_by_int64#"

let f_scannable (x : #(int * float * string) array) = get x #42L
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x #42L
[%%expect{|
external get : ('a : any separable). 'a array -> int64_u -> 'a
  = "%array_safe_get_indexed_by_int64#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x #42L
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x #42L
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string) =
  "%array_safe_get_indexed_by_int64#"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> int64_u
  -> #(float# * int * int64_u * bool) =
  "%array_safe_get_indexed_by_int64#"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string)
  = "%array_safe_get_indexed_by_int64#"
val get_scannable_app :
  #(int * float * string) array -> int64_u -> #(int * float * string) = <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool)
  = "%array_safe_get_indexed_by_int64#"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad : #(string * float#) array -> int64_u -> #(string * float#) =
  "%array_safe_get_indexed_by_int64#"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad : #(string * float#) array -> int64_u -> #(string * float#)
  = "%array_safe_get_indexed_by_int64#"
Line 3, characters 30-31:
3 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x #42L
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x #42L
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#) =
  "%array_safe_get_indexed_by_int64#"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#)
  = "%array_safe_get_indexed_by_int64#"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(***************************************)
(* Test 11: safe set indexed by int64_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> int64_u -> 'a -> unit =
  "%array_safe_set_indexed_by_int64#"

let f_scannable (x : #(int * float * string) array) = set x #42L #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x #42L #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> int64_u -> 'a -> unit
  = "%array_safe_set_indexed_by_int64#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = set x #42L #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x #42L #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string) -> unit =
  "%array_safe_set_indexed_by_int64#"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> int64_u
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_safe_set_indexed_by_int64#"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string) -> unit
  = "%array_safe_set_indexed_by_int64#"
val set_scannable_app :
  #(int * float * string) array -> int64_u -> #(int * float * string) -> unit =
  <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool) -> unit
  = "%array_safe_set_indexed_by_int64#"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> int64_u -> #(string * float#) -> unit =
  "%array_safe_set_indexed_by_int64#"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> int64_u -> #(string * float#) -> unit
  = "%array_safe_set_indexed_by_int64#"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x #42L #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x #42L #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#) -> unit =
  "%array_safe_set_indexed_by_int64#"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#) -> unit
  = "%array_safe_set_indexed_by_int64#"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*****************************************)
(* Test 12: unsafe get indexed by int64_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get : ('a : any mod separable) . 'a array -> int64_u -> 'a =
  "%array_unsafe_get_indexed_by_int64#"

let f_scannable (x : #(int * float * string) array) = get x #42L
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x #42L
[%%expect{|
external get : ('a : any separable). 'a array -> int64_u -> 'a
  = "%array_unsafe_get_indexed_by_int64#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x #42L
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x #42L
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string) =
  "%array_unsafe_get_indexed_by_int64#"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> int64_u
  -> #(float# * int * int64_u * bool) =
  "%array_unsafe_get_indexed_by_int64#"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string)
  = "%array_unsafe_get_indexed_by_int64#"
val get_scannable_app :
  #(int * float * string) array -> int64_u -> #(int * float * string) = <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool)
  = "%array_unsafe_get_indexed_by_int64#"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad : #(string * float#) array -> int64_u -> #(string * float#) =
  "%array_unsafe_get_indexed_by_int64#"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad : #(string * float#) array -> int64_u -> #(string * float#)
  = "%array_unsafe_get_indexed_by_int64#"
Line 3, characters 30-31:
3 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x #42L
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x #42L
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#) =
  "%array_unsafe_get_indexed_by_int64#"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#)
  = "%array_unsafe_get_indexed_by_int64#"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*****************************************)
(* Test 13: unsafe set indexed by int64_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set : ('a : any mod separable) . 'a array -> int64_u -> 'a -> unit =
  "%array_unsafe_set_indexed_by_int64#"

let f_scannable (x : #(int * float * string) array) = set x #42L #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x #42L #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> int64_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int64#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = set x #42L #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x #42L #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string) -> unit =
  "%array_unsafe_set_indexed_by_int64#"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> int64_u
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_unsafe_set_indexed_by_int64#"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array -> int64_u -> #(int * float * string) -> unit
  = "%array_unsafe_set_indexed_by_int64#"
val set_scannable_app :
  #(int * float * string) array -> int64_u -> #(int * float * string) -> unit =
  <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool) -> unit
  = "%array_unsafe_set_indexed_by_int64#"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int64_u -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> int64_u -> #(string * float#) -> unit =
  "%array_unsafe_set_indexed_by_int64#"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> int64_u -> #(string * float#) -> unit
  = "%array_unsafe_set_indexed_by_int64#"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x #42L #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x #42L #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#) -> unit =
  "%array_unsafe_set_indexed_by_int64#"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> int64_u -> #(int * int32x4#) -> unit
  = "%array_unsafe_set_indexed_by_int64#"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(***************************************)
(* Test 14: safe get indexed by int32_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get : ('a : any mod separable) . 'a array -> int32_u -> 'a =
  "%array_safe_get_indexed_by_int32#"

let f_scannable (x : #(int * float * string) array) = get x #42l
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x #42l
[%%expect{|
external get : ('a : any separable). 'a array -> int32_u -> 'a
  = "%array_safe_get_indexed_by_int32#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x #42l
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x #42l
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string) =
  "%array_safe_get_indexed_by_int32#"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> int32_u
  -> #(float# * int * int64_u * bool) =
  "%array_safe_get_indexed_by_int32#"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string)
  = "%array_safe_get_indexed_by_int32#"
val get_scannable_app :
  #(int * float * string) array -> int32_u -> #(int * float * string) = <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool)
  = "%array_safe_get_indexed_by_int32#"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad : #(string * float#) array -> int32_u -> #(string * float#) =
  "%array_safe_get_indexed_by_int32#"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad : #(string * float#) array -> int32_u -> #(string * float#)
  = "%array_safe_get_indexed_by_int32#"
Line 3, characters 30-31:
3 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x #42l
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x #42l
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#) =
  "%array_safe_get_indexed_by_int32#"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#)
  = "%array_safe_get_indexed_by_int32#"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(***************************************)
(* Test 15: safe set indexed by int32_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> int32_u -> 'a -> unit =
  "%array_safe_set_indexed_by_int32#"

let f_scannable (x : #(int * float * string) array) = set x #42l #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x #42l #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> int32_u -> 'a -> unit
  = "%array_safe_set_indexed_by_int32#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = set x #42l #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x #42l #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string) -> unit =
  "%array_safe_set_indexed_by_int32#"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> int32_u
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_safe_set_indexed_by_int32#"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string) -> unit
  = "%array_safe_set_indexed_by_int32#"
val set_scannable_app :
  #(int * float * string) array -> int32_u -> #(int * float * string) -> unit =
  <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool) -> unit
  = "%array_safe_set_indexed_by_int32#"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> int32_u -> #(string * float#) -> unit =
  "%array_safe_set_indexed_by_int32#"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> int32_u -> #(string * float#) -> unit
  = "%array_safe_set_indexed_by_int32#"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x #42l #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x #42l #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#) -> unit =
  "%array_safe_set_indexed_by_int32#"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#) -> unit
  = "%array_safe_set_indexed_by_int32#"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*****************************************)
(* Test 16: unsafe get indexed by int32_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get : ('a : any mod separable) . 'a array -> int32_u -> 'a =
  "%array_unsafe_get_indexed_by_int32#"

let f_scannable (x : #(int * float * string) array) = get x #42l
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x #42l
[%%expect{|
external get : ('a : any separable). 'a array -> int32_u -> 'a
  = "%array_unsafe_get_indexed_by_int32#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x #42l
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x #42l
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string) =
  "%array_unsafe_get_indexed_by_int32#"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> int32_u
  -> #(float# * int * int64_u * bool) =
  "%array_unsafe_get_indexed_by_int32#"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string)
  = "%array_unsafe_get_indexed_by_int32#"
val get_scannable_app :
  #(int * float * string) array -> int32_u -> #(int * float * string) = <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool)
  = "%array_unsafe_get_indexed_by_int32#"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad : #(string * float#) array -> int32_u -> #(string * float#) =
  "%array_unsafe_get_indexed_by_int32#"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad : #(string * float#) array -> int32_u -> #(string * float#)
  = "%array_unsafe_get_indexed_by_int32#"
Line 3, characters 30-31:
3 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x #42l
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x #42l
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#) =
  "%array_unsafe_get_indexed_by_int32#"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#)
  = "%array_unsafe_get_indexed_by_int32#"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*****************************************)
(* Test 17: unsafe set indexed by int32_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> int32_u -> 'a -> unit =
  "%array_unsafe_set_indexed_by_int32#"

let f_scannable (x : #(int * float * string) array) = set x #42l #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x #42l #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> int32_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_int32#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = set x #42l #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x #42l #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string) -> unit =
  "%array_unsafe_set_indexed_by_int32#"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> int32_u
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_unsafe_set_indexed_by_int32#"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array -> int32_u -> #(int * float * string) -> unit
  = "%array_unsafe_set_indexed_by_int32#"
val set_scannable_app :
  #(int * float * string) array -> int32_u -> #(int * float * string) -> unit =
  <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool) -> unit
  = "%array_unsafe_set_indexed_by_int32#"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int32_u -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> int32_u -> #(string * float#) -> unit =
  "%array_unsafe_set_indexed_by_int32#"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> int32_u -> #(string * float#) -> unit
  = "%array_unsafe_set_indexed_by_int32#"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x #42l #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x #42l #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#) -> unit =
  "%array_unsafe_set_indexed_by_int32#"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> int32_u -> #(int * int32x4#) -> unit
  = "%array_unsafe_set_indexed_by_int32#"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*******************************************)
(* Test 18: safe get indexed by nativeint_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get :
  ('a : any mod separable) . 'a array -> nativeint_u -> 'a =
  "%array_safe_get_indexed_by_nativeint#"

let f_scannable (x : #(int * float * string) array) = get x #42n
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x #42n
[%%expect{|
external get : ('a : any separable). 'a array -> nativeint_u -> 'a
  = "%array_safe_get_indexed_by_nativeint#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x #42n
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x #42n
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> nativeint_u -> #(int * float * string) =
  "%array_safe_get_indexed_by_nativeint#"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> nativeint_u
  -> #(float# * int * int64_u * bool) =
  "%array_safe_get_indexed_by_nativeint#"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> nativeint_u -> #(int * float * string)
  = "%array_safe_get_indexed_by_nativeint#"
val get_scannable_app :
  #(int * float * string) array -> nativeint_u -> #(int * float * string) =
  <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool)
  = "%array_safe_get_indexed_by_nativeint#"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#) =
  "%array_safe_get_indexed_by_nativeint#"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#)
  = "%array_safe_get_indexed_by_nativeint#"
Line 4, characters 30-31:
4 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x #42n
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x #42n
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#) =
  "%array_safe_get_indexed_by_nativeint#"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#)
  = "%array_safe_get_indexed_by_nativeint#"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*******************************************)
(* Test 19: safe set indexed by nativeint_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> nativeint_u -> 'a -> unit =
  "%array_safe_set_indexed_by_nativeint#"

let f_scannable (x : #(int * float * string) array) = set x #42n #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x #42n #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> nativeint_u -> 'a -> unit
  = "%array_safe_set_indexed_by_nativeint#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = set x #42n #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x #42n #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> nativeint_u -> #(int * float * string)
  -> unit =
  "%array_safe_set_indexed_by_nativeint#"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> nativeint_u
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_safe_set_indexed_by_nativeint#"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array ->
  nativeint_u -> #(int * float * string) -> unit
  = "%array_safe_set_indexed_by_nativeint#"
val set_scannable_app :
  #(int * float * string) array ->
  nativeint_u -> #(int * float * string) -> unit = <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool) -> unit
  = "%array_safe_set_indexed_by_nativeint#"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#) -> unit =
  "%array_safe_set_indexed_by_nativeint#"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#) -> unit
  = "%array_safe_set_indexed_by_nativeint#"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x #42n #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x #42n #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#) -> unit =
  "%array_safe_set_indexed_by_nativeint#"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#) -> unit
  = "%array_safe_set_indexed_by_nativeint#"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*********************************************)
(* Test 20: unsafe get indexed by nativeint_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] get :
  ('a : any mod separable) . 'a array -> nativeint_u -> 'a =
  "%array_unsafe_get_indexed_by_nativeint#"

let f_scannable (x : #(int * float * string) array) = get x #42n
let f_ignorable (x : #(float# * int * int64_u * bool) array) = get x #42n
[%%expect{|
external get : ('a : any separable). 'a array -> nativeint_u -> 'a
  = "%array_unsafe_get_indexed_by_nativeint#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> #(int * float * string) =
  <fun>
val f_ignorable :
  #(float# * int * int64_u * bool) array -> #(float# * int * int64_u * bool) =
  <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = get x #42n
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = get x #42n
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external get_scannable :
  #(int * float * string) array -> nativeint_u -> #(int * float * string) =
  "%array_unsafe_get_indexed_by_nativeint#"
let get_scannable_app a i = get_scannable a i

external get_ignorable :
  #(float# * int * int64_u * bool) array -> nativeint_u
  -> #(float# * int * int64_u * bool) =
  "%array_unsafe_get_indexed_by_nativeint#"
let get_ignorable_app a i = get_ignorable a i
[%%expect{|
external get_scannable :
  #(int * float * string) array -> nativeint_u -> #(int * float * string)
  = "%array_unsafe_get_indexed_by_nativeint#"
val get_scannable_app :
  #(int * float * string) array -> nativeint_u -> #(int * float * string) =
  <fun>
external get_ignorable :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool)
  = "%array_unsafe_get_indexed_by_nativeint#"
val get_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool) = <fun>
|}]

external get_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#) =
  "%array_unsafe_get_indexed_by_nativeint#"
let get_bad_app a i = get_bad a i
[%%expect{|
external get_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#)
  = "%array_unsafe_get_indexed_by_nativeint#"
Line 4, characters 30-31:
4 | let get_bad_app a i = get_bad a i
                                  ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = get x #42n
[%%expect{|
Line 1, characters 46-47:
1 | let f_bad (x : #(int * int32x4#) array) = get x #42n
                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external get_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#) =
  "%array_unsafe_get_indexed_by_nativeint#"
let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
[%%expect{|
external get_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#)
  = "%array_unsafe_get_indexed_by_nativeint#"
Line 4, characters 60-61:
4 | let get_ignorable_with_vec_app x i = get_ignorable_with_vec x i
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(*********************************************)
(* Test 21: unsafe set indexed by nativeint_u *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] set :
  ('a : any mod separable) . 'a array -> nativeint_u -> 'a -> unit =
  "%array_unsafe_set_indexed_by_nativeint#"

let f_scannable (x : #(int * float * string) array) = set x #42n #(1, 2.0, "3")

let f_ignorable (x : #(float# * int * int64_u * bool) array) =
  set x #42n #(#1.0, 2, #3L, true)
[%%expect{|
external set : ('a : any separable). 'a array -> nativeint_u -> 'a -> unit
  = "%array_unsafe_set_indexed_by_nativeint#" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = set x #42n #("1", #2.0)
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(string * float#) array) = set x #42n #("1", #2.0)
                                                   ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external set_scannable :
  #(int * float * string) array -> nativeint_u -> #(int * float * string)
  -> unit =
  "%array_unsafe_set_indexed_by_nativeint#"
let set_scannable_app a i x = set_scannable a i x

external set_ignorable :
  #(float# * int * int64_u * bool) array -> nativeint_u
  -> #(float# * int * int64_u * bool) -> unit =
  "%array_unsafe_set_indexed_by_nativeint#"
let set_ignorable_app a i x = set_ignorable a i x
[%%expect{|
external set_scannable :
  #(int * float * string) array ->
  nativeint_u -> #(int * float * string) -> unit
  = "%array_unsafe_set_indexed_by_nativeint#"
val set_scannable_app :
  #(int * float * string) array ->
  nativeint_u -> #(int * float * string) -> unit = <fun>
external set_ignorable :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool) -> unit
  = "%array_unsafe_set_indexed_by_nativeint#"
val set_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  nativeint_u -> #(float# * int * int64_u * bool) -> unit = <fun>
|}]

external set_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#) -> unit =
  "%array_unsafe_set_indexed_by_nativeint#"
let set_bad_app a i x = set_bad a i x
[%%expect{|
external set_bad :
  #(string * float#) array -> nativeint_u -> #(string * float#) -> unit
  = "%array_unsafe_set_indexed_by_nativeint#"
Line 4, characters 32-33:
4 | let set_bad_app a i x = set_bad a i x
                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) v = set x #42n #(1, v)
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(int * int32x4#) array) v = set x #42n #(1, v)
                                                    ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external set_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#) -> unit =
  "%array_unsafe_set_indexed_by_nativeint#"
let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
[%%expect{|
external set_ignorable_with_vec :
  #(int * int32x4#) array -> nativeint_u -> #(int * int32x4#) -> unit
  = "%array_unsafe_set_indexed_by_nativeint#"
Line 4, characters 62-63:
4 | let set_ignorable_with_vec_app x i v = set_ignorable_with_vec x i #(1, v)
                                                                  ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(**********************)
(* Test 22: arrayblit *)

(* An array poly version works at valid product layouts. *)
external[@layout_poly] blit :
  ('a : any mod separable) . 'a array -> int -> 'a array -> int -> int -> unit =
  "%arrayblit"

let f_scannable (x : #(int * float * string) array) = blit x 0 x 2 3

let f_ignorable (x : #(float# * int * int64_u * bool) array) = blit x 0 x 2 3
[%%expect{|
external blit :
  ('a : any separable). 'a array -> int -> 'a array -> int -> int -> unit
  = "%arrayblit" [@@layout_poly]
val f_scannable : #(int * float * string) array -> unit = <fun>
val f_ignorable : #(float# * int * int64_u * bool) array -> unit = <fun>
|}]

(* But not on the bad ones. *)
let f_bad (x : #(string * float#) array) = blit x 0 x 2 3
[%%expect{|
Line 1, characters 48-49:
1 | let f_bad (x : #(string * float#) array) = blit x 0 x 2 3
                                                    ^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* And similarly if we specialize it at declaration time. *)
external blit_scannable :
  #(int * float * string) array -> int -> #(int * float * string) array
  -> int -> int -> unit =
  "%arrayblit"
let blit_scannable_app a1 i1 a2 i2 len = blit_scannable a1 i2 a2 i2 len

external blit_ignorable :
  #(float# * int * int64_u * bool) array -> int
  -> #(float# * int * int64_u * bool) array -> int -> int -> unit =
  "%arrayblit"
let blit_ignorable_app a1 i1 a2 i2 len = blit_ignorable a1 i1 a2 i2 len
[%%expect{|
external blit_scannable :
  #(int * float * string) array ->
  int -> #(int * float * string) array -> int -> int -> unit = "%arrayblit"
val blit_scannable_app :
  #(int * float * string) array ->
  'a -> #(int * float * string) array -> int -> int -> unit = <fun>
external blit_ignorable :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) array -> int -> int -> unit
  = "%arrayblit"
val blit_ignorable_app :
  #(float# * int * int64_u * bool) array ->
  int -> #(float# * int * int64_u * bool) array -> int -> int -> unit = <fun>
|}]

external blit_bad :
  #(string * float#) array -> int -> #(string * float#) array
  -> int -> int -> unit =
  "%arrayblit"
let blit_bad_app a1 i1 a2 i2 len = blit_bad a1 i1 a2 i2 len
[%%expect{|
external blit_bad :
  #(string * float#) array ->
  int -> #(string * float#) array -> int -> int -> unit = "%arrayblit"
Line 5, characters 44-46:
5 | let blit_bad_app a1 i1 a2 i2 len = blit_bad a1 i1 a2 i2 len
                                                ^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(string * float#), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(* Unboxed vectors are also rejected. *)
let f_bad (x : #(int * int32x4#) array) = blit x 0 x 2 3
[%%expect{|
Line 1, characters 47-48:
1 | let f_bad (x : #(int * int32x4#) array) = blit x 0 x 2 3
                                                   ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

external blit_ignorable_with_vec :
  #(int * int32x4#) array -> int -> #(int * int32x4#) array
  -> int -> int -> unit =
  "%arrayblit"
let blit_ignorable_with_vec_app x = blit_ignorable_with_vec x 0 x 2 3
[%%expect{|
external blit_ignorable_with_vec :
  #(int * int32x4#) array ->
  int -> #(int * int32x4#) array -> int -> int -> unit = "%arrayblit"
Line 5, characters 60-61:
5 | let blit_ignorable_with_vec_app x = blit_ignorable_with_vec x 0 x 2 3
                                                                ^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(************************************************)
(* Test 23: Abstract [value mod external] types *)

(* These should work like [int] - be allowed in both product arrays. *)

external[@layout_poly] get : ('a : any mod separable) . 'a array -> int -> 'a =
  "%array_safe_get"

let f1 (type a : value mod external_) (x : #(float# * a * int * int64_u) array) =
  get x 42
[%%expect{|
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
val f1 :
  ('a : value mod external_).
    #(float# * 'a * int * int64_u) array -> #(float# * 'a * int * int64_u) =
  <fun>
|}]

let f2 (type a : value mod external_) (x : #(string * a * bool option) array) =
  get x 42
[%%expect{|
val f2 :
  ('a : value mod external_).
    #(string * 'a * bool option) array -> #(string * 'a * bool option) =
  <fun>
|}]

(***********************************)
(* Test 24: any is always rejected *)

(* Even just for length it must be rejected - we wouldn't know what to divide
   by. *)

(* CR layouts v7.1: change these tests to be about just "any" once we move to
   product arrays to beta. *)
external[@layout_poly] len : ('a : any mod separable) . 'a array -> int =
  "%array_length"

let f_any_1 (type a : any mod separable) (x : #(float# * a * int * int64_u) array) =
  len x
[%%expect{|
external len : ('a : any separable). 'a array -> int = "%array_length"
  [@@layout_poly]
Line 5, characters 6-7:
5 |   len x
          ^
Error: The value "x" has type "#(float# * a * int * int64_u) array"
       but an expression was expected of type "'a array"
       The layout of #(float# * a * int * int64_u) is
           float64 & any separable & value non_pointer & bits64
         because it is an unboxed tuple.
       But the layout of #(float# * a * int * int64_u) must be representable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
       Note: The layout of immediate is value non_pointer.
|}]

let f_any_2 (type a : any mod separable) (x : #(string * a * bool option) array) =
  len x
[%%expect{|
Line 2, characters 6-7:
2 |   len x
          ^
Error: The value "x" has type "#(string * a * bool option) array"
       but an expression was expected of type "'a array"
       The layout of #(string * a * bool option) is
           value non_float & any separable & value non_float
         because it is an unboxed tuple.
       But the layout of #(string * a * bool option) must be representable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

let f_any_external_1 (type a : any mod separable mod external_)
      (x : #(float# * a * int * int64_u) array) = len x
[%%expect{|
Line 2, characters 54-55:
2 |       (x : #(float# * a * int * int64_u) array) = len x
                                                          ^
Error: The value "x" has type "#(float# * a * int * int64_u) array"
       but an expression was expected of type "'a array"
       The layout of #(float# * a * int * int64_u) is
           float64 & any separable & value non_pointer & bits64
         because it is an unboxed tuple.
       But the layout of #(float# * a * int * int64_u) must be representable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
       Note: The layout of immediate is value non_pointer.
|}]

let f_any_external_2 (type a : any mod separable mod external_)
      (x : #(string * a * bool option) array) = len x
[%%expect{|
Line 2, characters 52-53:
2 |       (x : #(string * a * bool option) array) = len x
                                                        ^
Error: The value "x" has type "#(string * a * bool option) array"
       but an expression was expected of type "'a array"
       The layout of #(string * a * bool option) is
           value non_float & any separable & value non_float
         because it is an unboxed tuple.
       But the layout of #(string * a * bool option) must be representable
         because it's the layout polymorphic type in an external declaration
         ([@layout_poly] forces all variables of layout 'any' to be
         representable at call sites).
       Note: The kinds mutable_data, immutable_data, and sync_data have
       the layout value non_float.
|}]

(****************************************************)
(* Test 25: literal expressions have the same rules *)

(* CR layouts v7.1: Make sure literals are also adequately tested by the middle-
   and back-ends when that support arrives. *)

let f_scannable_literal (type a : value mod external_)
      (x : int) (y : a) (z : bool option) = [| #(x, y, z) |]
let f_scannable_empty_literal (type a : value mod external_)
  : #(int * a * bool option) array = [| |]
[%%expect{|
val f_scannable_literal :
  ('a : value mod external_).
    int -> 'a -> bool option -> #(int * 'a * bool option) array =
  <fun>
val f_scannable_empty_literal :
  ('a : value mod external_). #(int * 'a * bool option) array = [||]
|}]

let f_ignorable_literal (type a : value mod external_)
      (x : int) (y : a) (z : #(int64_u * float#)) = [| #(x, y, z) |]
let f_ignorable_empty_literal (type a : value mod external_)
  : #(int * a * #(int64_u * float#)) array = [| |]
[%%expect{|
val f_ignorable_literal :
  ('a : value mod external_).
    int ->
    'a -> #(int64_u * float#) -> #(int * 'a * #(int64_u * float#)) array =
  <fun>
val f_ignorable_empty_literal :
  ('a : value mod external_). #(int * 'a * #(int64_u * float#)) array =
  [||]
|}]

let f_illegal_literal (type a : value mod external_)
      (x : float#) (y : a) (z : bool option) = [| #(x, y, z) |]
[%%expect{|
Line 2, characters 47-63:
2 |       (x : float#) (y : a) (z : bool option) = [| #(x, y, z) |]
                                                   ^^^^^^^^^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(float# * a * bool option), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

let f_illegal_empty_literal (type a : value mod external_)
  : #(float# * a * bool option) array = [| |]
[%%expect{|
Lines 1-2, characters 28-45:
1 | ............................(type a : value mod external_)
2 |   : #(float# * a * bool option) array = [| |]
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(float# * 'a * bool option), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(*************************************************)
(* Test 26: literal patterns have the same rules *)

let f_scannable_literal arr : #(bool option * string * int) =
  match arr with
  | [| |] -> #(None, "hi", 42)
  | [| #(x, y, z) |] -> #(z, y, x)
  | _ -> assert false
[%%expect{|
val f_scannable_literal :
  #(int * string * bool option) array -> #(bool option * string * int) =
  <fun>
|}]

let f_ignorable_literal arr : #(#(int64_u * float#) * int32_u * int) =
  match arr with
  | [| |] -> #(#(#42L, #3.14), #10l, 43)
  | [| #(x, y, #(z, q)) |] -> #(#(q, z), y, x)
  | _ -> assert false
[%%expect{|
val f_ignorable_literal :
  #(int * int32_u * #(float# * int64_u)) array ->
  #(#(int64_u * float#) * int32_u * int) = <fun>
|}]

let f_illegal_literal : #(float# * bool option * int) array -> int =
  function
  | [| #(a,b,c) |] -> 1
  | _ -> 0
[%%expect{|
Line 3, characters 4-18:
3 |   | [| #(a,b,c) |] -> 1
        ^^^^^^^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(float# * bool option * int), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

let f_illegal_empty_literal : #(float# * bool option * int) array -> int =
  function
  | [| |] -> 0
  | _ -> 1
[%%expect{|
Line 3, characters 4-9:
3 |   | [| |] -> 0
        ^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is peformed for an array whose
       element type is #(float# * bool option * int), which is an unboxed product
       that is not external and contains a type with the non-scannable
       layout float64.
       Hint: if the array contents should not be scanned, annotating
       contained abstract types as [mod external] may resolve this error.
|}]

(***************************************************)
(* Test 27: Typing of %array_element_size_in_bytes *)

(* We check you get an error if using a non-value on either side, to guard
   against people thinking you use it with the element type rather than the
   array. *)

external[@layout_poly] bytes_bad1 : ('a : any mod separable). 'a -> int
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 36-71:
1 | external[@layout_poly] bytes_bad1 : ('a : any mod separable). 'a -> int
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%array_element_size_in_bytes] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external bytes_bad2 : ('a : any mod separable). 'a -> int
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 48-50:
1 | external bytes_bad2 : ('a : any mod separable). 'a -> int
                                                    ^^
Error: Types in an external must have a representable layout.
       The layout of 'a is any separable
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because it's the type of an argument in an external declaration.
|}]

external bytes_bad3 : float# -> int
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 22-35:
1 | external bytes_bad3 : float# -> int
                          ^^^^^^^^^^^^^
Error: The primitive [%array_element_size_in_bytes] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external bytes_bad4 : #(int * int) -> int
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 22-41:
1 | external bytes_bad4 : #(int * int) -> int
                          ^^^^^^^^^^^^^^^^^^^
Error: The primitive [%array_element_size_in_bytes] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external[@layout_poly] bytes_bad5 : ('a : any mod separable). int -> 'a
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 36-71:
1 | external[@layout_poly] bytes_bad5 : ('a : any mod separable). int -> 'a
                                        ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%array_element_size_in_bytes] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external bytes_bad6 : ('a : any mod separable). int -> 'a
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 55-57:
1 | external bytes_bad6 : ('a : any mod separable). int -> 'a
                                                           ^^
Error: Types in an external must have a representable layout.
       The layout of 'a is any separable
         because of the annotation on the universal variable 'a.
       But the layout of 'a must be representable
         because it's the type of the result of an external declaration.
|}]

external bytes_bad7 : int -> float#
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 22-35:
1 | external bytes_bad7 : int -> float#
                          ^^^^^^^^^^^^^
Error: The primitive [%array_element_size_in_bytes] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external bytes_bad8 : int -> #(float# * float#)
  = "%array_element_size_in_bytes"
[%%expect{|
Line 1, characters 22-47:
1 | external bytes_bad8 : int -> #(float# * float#)
                          ^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The primitive [%array_element_size_in_bytes] is used in an invalid declaration.
       The declaration contains argument/return types with the wrong layout.
|}]

external[@layout_poly] bytes_good1 : ('a : any mod separable). 'a array -> int
  = "%array_element_size_in_bytes"
[%%expect{|
external bytes_good1 : ('a : any separable). 'a array -> int
  = "%array_element_size_in_bytes" [@@layout_poly]
|}]

external bytes_good2 : int array -> int
  = "%array_element_size_in_bytes"
[%%expect{|
external bytes_good2 : int array -> int = "%array_element_size_in_bytes"
|}]

external bytes_good3 : float# array -> int
  = "%array_element_size_in_bytes"
[%%expect{|
external bytes_good3 : float# array -> int = "%array_element_size_in_bytes"
|}]

external bytes_good4 : #(float# * int) array -> int
  = "%array_element_size_in_bytes"
[%%expect{|
external bytes_good4 : #(float# * int) array -> int
  = "%array_element_size_in_bytes"
|}]
