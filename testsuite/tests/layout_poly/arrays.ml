(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_beta";
 { expect; }
 { expect.opt; }
*)

external to_int32 : int32_u -> int32 = "%box_int32"

external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
external set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
external unsafe_get : ('a : any separable). 'a array -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
external unsafe_set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set" [@@layout_poly]
[%%expect{|
external to_int32 : int32_u -> int32 = "%box_int32"
external get : ('a : any separable). 'a array -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
external set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
external unsafe_get : ('a : any separable). 'a array -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
external unsafe_set : ('a : any separable). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set" [@@layout_poly]
|}]

(* template array of int *)

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair 42 43 in
  assert (get pair 0 = 42);
  assert (get pair 1 = 43);
  set pair 0 41;
  assert (get pair 0 = 41);
  assert (get pair 1 = 43);
  unsafe_set pair 1 44;
  assert (get pair 0 = 41);
  assert (get pair 1 = 44)

[%%expect{|
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair 42 43 in
  let _ = get pair 2 in
  ()
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair 42 43 in
  set pair 2 44
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]


(* template array of int32_u *)

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #42l #43l in
  assert (to_int32 (get pair 0) = 42l);
  assert (to_int32 (get pair 1) = 43l);
  set pair 0 #41l;
  assert (to_int32 (get pair 0) = 41l);
  assert (to_int32 (get pair 1) = 43l);
  unsafe_set pair 1 #44l;
  assert (to_int32 (get pair 0) = 41l);
  assert (to_int32 (get pair 1) = 44l);

[%%expect{|
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #42l #43l in
  let _ = get pair 2 in
  ()
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #42l #43l in
  set pair 2 #44l
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

(* template array of #(int * int) *)

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(42, 43) #(44, 45) in
  let #(x, y) = get pair 0 in
  let #(z, w) = get pair 1 in
  assert (x = 42 && y = 43 && z = 44 && w = 45);
  set pair 0 #(46, 47);
  let #(x, y) = get pair 0 in
  let #(z, w) = get pair 1 in
  assert (x = 46 && y = 47 && z = 44 && w = 45);
  unsafe_set pair 1 #(48, 49);
  let #(x, y) = get pair 0 in
  let #(z, w) = get pair 1 in
  assert (x = 46 && y = 47 && z = 48 && w = 49);

[%%expect{|
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(42, 43) #(44, 45) in
  let _ = get pair 2 in
  ()
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(42, 43) #(44, 45) in
  set pair 2 #(46, 47)
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

(* template array of #(int32_u * int32_u) *)

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(#42l, #43l) #(#44l, #45l) in
  let #(x, y) = get pair 0 in
  let #(z, w) = get pair 1 in
  assert (to_int32 x = 42l && to_int32 y = 43l
          && to_int32 z = 44l && to_int32 w = 45l);
  set pair 0 #(#46l, #47l);
  let #(x, y) = get pair 0 in
  let #(z, w) = get pair 1 in
  assert (to_int32 x = 46l && to_int32 y = 47l
          && to_int32 z = 44l && to_int32 w = 45l);
  unsafe_set pair 1 #(#48l, #49l);
  let #(x, y) = get pair 0 in
  let #(z, w) = get pair 1 in
  assert (to_int32 x = 46l && to_int32 y = 47l
          && to_int32 z = 48l && to_int32 w = 49l);

[%%expect{|
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(#42l, #43l) #(#44l, #45l) in
  let _ = get pair 2 in
  ()
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(#42l, #43l) #(#44l, #45l) in
  set pair 2 #(#46l, #47l)
[%%expect{|
Exception: Invalid_argument "index out of bounds".
|}]

(* template array of #(int * int32_u) *)

(* Interestingly, this example actually works in the non-lpoly case, since tagged
   [int]s are gc-ignorable. But lambda instantiates the template once for layout
   (value & bits32), which is not necessarily ignorable. *)
let mixed (a : #(int * int32_u)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a

[%%expect{|
Line 2, characters 26-37:
2 |   let poly_ mk_pair x y = [| x ; y |] in
                              ^^^^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is instantiated at element layout #(?, int32),
       which contains the non-scannable layout int32.
|}]

(* template array of #(int32x4# * int32x4#) *)

let vector (a : #(int32x4# * int32x4#)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a

[%%expect{|
Line 2, characters 26-37:
2 |   let poly_ mk_pair x y = [| x ; y |] in
                              ^^^^^^^^^^^
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

(* test array kind glb computations *)

(* When specializing array primitives, we compute the meet of:
   - The array kind we get from looking at the primitive name
   - The array kind we get from looking at layouts of the primitive's arguments
   But in the case of a layout-polymorphic array, the primitive's arguments don't tell us
   anything, so we just report an error. *)

external flen : ('a : any separable) . 'a array -> int =
  "%floatarray_length" [@@layout_poly]
[%%expect{|
external flen : ('a : any separable). 'a array -> int = "%floatarray_length"
  [@@layout_poly]
|}]

let () =
  let poly_ f x = flen [| x |] in
  ignore f
[%%expect{|
Line 2, characters 18-30:
2 |   let poly_ f x = flen [| x |] in
                      ^^^^^^^^^^^^
Error: Primitive "%floatarray_length" can't be used on arrays with unknown element layouts.
|}]
