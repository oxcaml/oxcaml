(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_beta -extension comprehensions";
 { expect; }
 { expect.opt; }
*)

external to_int32 : int32_u -> int32 = "%box_int32"
external to_float : float# -> float = "%box_float"

external get : ('a : any separable).
  ('a array[@local_opt]) -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
external set : ('a : any separable).
  ('a array[@local_opt]) -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
external unsafe_get : ('a : any separable).
  ('a array[@local_opt]) -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
external unsafe_set : ('a : any separable).
  ('a array[@local_opt]) -> int -> 'a -> unit
  = "%array_unsafe_set" [@@layout_poly]
[%%expect{|
external to_int32 : int32_u -> int32 = "%box_int32"
external to_float : float# -> float = "%box_float"
external get : ('a : any separable). ('a array [@local_opt]) -> int -> 'a
  = "%array_safe_get" [@@layout_poly]
external set :
  ('a : any separable). ('a array [@local_opt]) -> int -> 'a -> unit
  = "%array_safe_set" [@@layout_poly]
external unsafe_get :
  ('a : any separable). ('a array [@local_opt]) -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
external unsafe_set :
  ('a : any separable). ('a array [@local_opt]) -> int -> 'a -> unit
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

(* template array of float *)
let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair 42.0 43.0 in
  assert (get pair 0 = 42.0);
  assert (get pair 1 = 43.0);
  set pair 0 41.0;
  assert (get pair 0 = 41.0);
  assert (get pair 1 = 43.0);
  unsafe_set pair 1 44.0;
  assert (get pair 0 = 41.0);
  assert (get pair 1 = 44.0)
[%%expect{|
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
  assert (to_int32 (get pair 1) = 44l)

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
  assert (x = 46 && y = 47 && z = 48 && w = 49)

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
          && to_int32 z = 48l && to_int32 w = 49l)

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

(* template array of two layout variables *)

let () =
  let poly_ mk_pair x y = [| #(x, y) |] in
  let pair = mk_pair #42l #43l in
  let #(x, y) = get pair 0 in
  assert (to_int32 x = 42l && to_int32 y = 43l);
  let #(s, t) = get (mk_pair "a" "b") 0 in
  assert (s = "a" && t = "b")
[%%expect{|
|}]

(* A template with an external component and a fixed int32_u component. *)

let poly_ f (x : ('a : any separable mod external_)) (y : int32_u) =
  [| #(y, x) |]
[%%expect{|
val poly_ f : 'a -> int32_u -> #(int32_u * 'a) array = <lpoly>
|}]

(* A fixed unboxed component is compatible with some instantiations only. *)
let () =
  let poly_ f x = [| #(#1l, x) |] in
  let #(i, x) = get (f #1.5) 0 in
  assert (to_int32 i = 1l && to_float x = 1.5)
[%%expect{|
|}]

let () =
  let poly_ f x = ignore [| #(#1l, x) |] in
  f "a"
[%%expect{|
Line 2, characters 25-40:
2 |   let poly_ f x = ignore [| #(#1l, x) |] in
                             ^^^^^^^^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is instantiated at element layout #(int32,?),
       which contains the non-scannable layout int32.
|}]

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
       But this array operation is instantiated at element layout #(?,int32),
       which contains the non-scannable layout int32.
|}]

(* Handling template arrays with unsupported layouts *)

type ('a : any separable) with_array = { arr : 'a array; elt : unit -> 'a }
[%%expect{|
type ('a : any separable) with_array = { arr : 'a array; elt : unit -> 'a; }
|}]

let pass_mixed (r : #(int * int32_u) with_array) =
  let poly_ pass r =
    let _elt = r.elt () in
    r.arr
  in
  pass r

[%%expect{|
val pass_mixed : #(int * int32_u) with_array -> #(int * int32_u) array =
  <fun>
|}]

(* Reading the array, unlike passing it through, needs its representation. *)
let read_mixed (r : #(int * int32_u) with_array) =
  let poly_ read r =
    let _elt = r.elt () in
    get r.arr 0
  in
  read r

[%%expect{|
Line 4, characters 4-15:
4 |     get r.arr 0
        ^^^^^^^^^^^
Error: An unboxed product array element must be formed from all
       external types (which are ignored by the gc) or all gc-scannable types.
       But this array operation is instantiated at element layout #(?,int32),
       which contains the non-scannable layout int32.
|}]

(* Only flat products of two or four vec128s can represent split vectors. *)

let vector2 (a : #(int32x4# * int32x4#)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a

let vector4 (a : #(int32x4# * int32x4# * int32x4# * int32x4#)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a
[%%expect{|
val vector2 : #(int32x4# * int32x4#) -> #(int32x4# * int32x4#) array = <fun>
val vector4 :
  #(int32x4# * int32x4# * int32x4# * int32x4#) ->
  #(int32x4# * int32x4# * int32x4# * int32x4#) array = <fun>
|}]

let vector3 (a : #(int32x4# * int32x4# * int32x4#)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a

[%%expect{|
Lines 2-3, characters 2-13:
2 | ..let poly_ mk_pair x y = [| x ; y |] in
3 |   mk_pair a a
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

let nested_vector (a : #(#(int32x4# * int32x4#) * int64_u)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a
[%%expect{|
Lines 2-3, characters 2-13:
2 | ..let poly_ mk_pair x y = [| x ; y |] in
3 |   mk_pair a a
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

let nested_vectors (a : #(#(int32x4# * int32x4#) * #(int32x4# * int32x4#))) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a
[%%expect{|
Lines 2-3, characters 2-13:
2 | ..let poly_ mk_pair x y = [| x ; y |] in
3 |   mk_pair a a
Error: Unboxed vector types are not yet supported in arrays of unboxed
       products.
|}]

let vector_pair (x : int32x4#) =
  let poly_ f y = [| #(x, y) |] in
  f x
[%%expect{|
val vector_pair : int32x4# -> #(int32x4# * int32x4#) array = <fun>
|}]

(* template array of unit# *)

let () =
  let poly_ mk x = ignore [| x |] in
  mk #()
[%%expect{|
Line 2, characters 26-33:
2 |   let poly_ mk x = ignore [| x |] in
                              ^^^^^^^
Error: Types whose layout contains [void] are not yet supported in arrays.
|}]

let () =
  let poly_ mk x = ignore [| #(1, #(2, x)) |] in
  mk #()
[%%expect{|
Line 2, characters 26-45:
2 |   let poly_ mk x = ignore [| #(1, #(2, x)) |] in
                              ^^^^^^^^^^^^^^^^^^^
Error: Types whose layout contains [void] are not yet supported in arrays.
|}]

(* Array comprehensions constrain [x] to [value_or_null]. *)

let poly_ f x = [| x for _i = 0 to 1 |]
[%%expect{|
Line 1, characters 10-11:
1 | let poly_ f x = [| x for _i = 0 to 1 |]
              ^
Error: This binding has no layout variables, so "poly_" has no effect.
       Consider using a regular "let" instead.
|}]

(* Some primitives are specific to a particular array representation.
   Those ones can't be used with layout polymorphic arrays. *)

external flen : ('a : any separable). ('a array[@local_opt]) -> int
  = "%floatarray_length" [@@layout_poly]
[%%expect{|
external flen : ('a : any separable). ('a array [@local_opt]) -> int
  = "%floatarray_length" [@@layout_poly]
|}]

let () =
  let poly_ f x = flen [| x |] in
  ignore f
[%%expect{|
Line 2, characters 18-30:
2 |   let poly_ f x = flen [| x |] in
                      ^^^^^^^^^^^^
Error: Primitive "%floatarray_length" can't be used on arrays
       with variable element layouts.
|}]

(* Closing over sort variables in array element layouts *)

external length : ('a : any separable). ('a array[@local_opt]) -> int
  = "%array_length" [@@layout_poly]
external make : ('a : any separable). int -> 'a -> 'a array
  = "%makearray_dynamic" [@@layout_poly]
external blit :
  ('a : any separable). 'a array -> int -> 'a array -> int -> int -> unit
  = "%arrayblit" [@@layout_poly]
external element_size_in_bytes : ('a : any separable). 'a array -> int
  = "%array_element_size_in_bytes" [@@layout_poly]
external ignore_poly : ('a : any). 'a -> unit = "%ignore" [@@layout_poly]
[%%expect{|
external length : ('a : any separable). ('a array [@local_opt]) -> int
  = "%array_length" [@@layout_poly]
external make : ('a : any separable). int -> 'a -> 'a array
  = "%makearray_dynamic" [@@layout_poly]
external blit :
  ('a : any separable). 'a array -> int -> 'a array -> int -> int -> unit
  = "%arrayblit" [@@layout_poly]
external element_size_in_bytes : ('a : any separable). 'a array -> int
  = "%array_element_size_in_bytes" [@@layout_poly]
external ignore_poly : ('a : any). 'a -> unit = "%ignore" [@@layout_poly]
|}]

let () =
  let poly_ f x =
    let arr = [| x |] in
    let poly_ g _y = arr in
    g 0
  in
  ignore (f #42l)
[%%expect{|
|}]

(* The inner template closes over the layouts of [x] and [y]. *)
let () =
  let poly_ f x y =
    let a = make 2 #(0, #(x, y)) in
    let poly_ g _z =
      set a 1 #(1, #(x, y));
      blit a 1 a 0 1;
      assert (length a = 2);
      assert (element_size_in_bytes a =
              element_size_in_bytes [| #(0, #42l, #1.5) |]);
      get a 0
    in
    g 0
  in
  let #(i, #(x, y)) = f #42l #1.5 in
  assert (i = 1 && to_int32 x = 42l && to_float y = 1.5)
[%%expect{|
|}]

(* Parraylength *)
let () =
  let poly_ f arr =
    let poly_ g _y = length arr in
    g 0
  in
  assert (f [| #42l; #43l |] = 2)
[%%expect{|
|}]

(* Pmakearray *)
let () =
  let poly_ f x =
    let poly_ g _y = ignore [| x |] in
    g 0
  in
  f #42l
[%%expect{|
|}]

(* Pmakearray_dynamic *)
let () =
  let poly_ f x =
    let poly_ g _y = ignore (make 1 x) in
    g 0
  in
  f #42l
[%%expect{|
|}]

(* Parrayblit *)
let () =
  let poly_ f arr =
    let poly_ g _y = blit arr 0 arr 1 1 in
    g 0
  in
  let arr = [| #42l; #43l |] in
  f arr;
  assert (to_int32 (get arr 1) = 42l)
[%%expect{|
|}]

(* Parrayrefs *)
let () =
  let poly_ f arr =
    let poly_ g _y = ignore_poly (get arr 0) in
    g 0
  in
  f [| #42l |]
[%%expect{|
|}]

(* Parrayrefu *)
let () =
  let poly_ f arr =
    let poly_ g _y = ignore_poly (unsafe_get arr 0) in
    g 0
  in
  f [| #42l |]
[%%expect{|
|}]

(* Parraysets *)
let () =
  let poly_ f arr x =
    let poly_ g _y = set arr 0 x in
    g 0
  in
  let arr = [| #42l |] in
  f arr #43l;
  assert (to_int32 (get arr 0) = 43l)
[%%expect{|
|}]

(* Parraysetu *)
let () =
  let poly_ f arr x =
    let poly_ g _y = unsafe_set arr 0 x in
    g 0
  in
  let arr = [| #42l |] in
  f arr #43l;
  assert (to_int32 (get arr 0) = 43l)
[%%expect{|
|}]

(* Parray_element_size_in_bytes *)
let () =
  let poly_ f arr =
    let poly_ g _y = element_size_in_bytes arr in
    g 0
  in
  assert (f [| #42l |] = element_size_in_bytes [| #42l |])
[%%expect{|
|}]

(* mixed block shapes containing template arrays *)

let () =
  let poly_ f x = [ [| x |] ] in
  ignore (f #42l)
[%%expect{|
|}]

(* %makearray_dynamic_uninit on template arrays *)

external make_uninit : ('a : any separable). int -> 'a array
  = "%makearray_dynamic_uninit" [@@layout_poly]
[%%expect{|
external make_uninit : ('a : any separable). int -> 'a array
  = "%makearray_dynamic_uninit" [@@layout_poly]
|}]

let () =
  let poly_ f x =
    let arr = make_uninit 1 in
    set arr 0 x;
    arr
  in
  ignore (f #42l)
[%%expect{|
Line 3, characters 14-27:
3 |     let arr = make_uninit 1 in
                  ^^^^^^^^^^^^^
Error: Primitive "%makearray_dynamic_uninit" can't be used on arrays
       with variable element layouts.
|}]

let () =
  let poly_ f x =
    let arr = make_uninit 1 in
    set arr 0 #(#1l, x);
    arr
  in
  ignore (f #42l)
[%%expect{|
Line 3, characters 14-27:
3 |     let arr = make_uninit 1 in
                  ^^^^^^^^^^^^^
Error: Primitive "%makearray_dynamic_uninit" can't be used on arrays
       with variable element layouts.
|}]

(* lpoly access and mutation at different types/layouts *)

let () =
  let poly_ swap arr =
    let x = get arr 0 in
    set arr 0 (unsafe_get arr 1);
    unsafe_set arr 1 x
  in
  let ints = [| 1; 2 |] in
  swap ints;
  assert (get ints 0 = 2 && get ints 1 = 1);
  let floats = [| 1.0; 2.0 |] in
  swap floats;
  assert (get floats 0 = 2.0 && get floats 1 = 1.0);
  let int32s = [| #1l; #2l |] in
  swap int32s;
  assert (to_int32 (get int32s 0) = 2l && to_int32 (get int32s 1) = 1l);
  let float_us = [| #1.0; #2.0 |] in
  swap float_us;
  assert (to_float (get float_us 0) = 2.0 && to_float (get float_us 1) = 1.0)
[%%expect{|
|}]

(* with stack allocation *)

let () =
  let poly_ swap arr =
    let x = get arr 0 in
    set arr 0 (unsafe_get arr 1);
    unsafe_set arr 1 x
  in
  let ints = stack_ [| 1; 2 |] in
  swap ints;
  assert (get ints 0 = 2 && get ints 1 = 1);
  let floats = stack_ [| 1.0; 2.0 |] in
  swap floats;
  assert (get floats 0 = 2.0 && get floats 1 = 1.0);
  let int32s = stack_ [| #1l; #2l |] in
  swap int32s;
  assert (to_int32 (get int32s 0) = 2l && to_int32 (get int32s 1) = 1l);
  let float_us = stack_ [| #1.0; #2.0 |] in
  swap float_us;
  assert (to_float (get float_us 0) = 2.0 && to_float (get float_us 1) = 1.0)
[%%expect{|
|}]

(* lpoly make with different types/layouts *)

let () =
  let poly_ make_pair x = make 2 x in
  let ints = make_pair 1 in
  assert (length ints = 2 && get ints 0 = 1 && get ints 1 = 1);
  let floats = make_pair 1.0 in
  assert (length floats = 2 && get floats 0 = 1.0 && get floats 1 = 1.0);
  let int32s = make_pair #1l in
  assert (length int32s = 2
          && to_int32 (get int32s 0) = 1l && to_int32 (get int32s 1) = 1l);
  let float_us = make_pair #1.0 in
  assert (length float_us = 2
          && to_float (get float_us 0) = 1.0 && to_float (get float_us 1) = 1.0)
[%%expect{|
|}]

(* lpoly blit with different types/layouts *)

let () =
  let poly_ copy src dst = blit src 0 dst 1 (length src) in
  let ints = [| 0; 0; 0 |] in
  copy [| 1; 2 |] ints;
  assert (get ints 0 = 0 && get ints 1 = 1 && get ints 2 = 2);
  let floats = [| 0.0; 0.0; 0.0 |] in
  copy [| 1.0; 2.0 |] floats;
  assert (get floats 0 = 0.0 && get floats 1 = 1.0 && get floats 2 = 2.0);
  let int32s = [| #0l; #0l; #0l |] in
  copy [| #1l; #2l |] int32s;
  assert (to_int32 (get int32s 0) = 0l && to_int32 (get int32s 1) = 1l
          && to_int32 (get int32s 2) = 2l);
  let float_us = [| #0.0; #0.0; #0.0 |] in
  copy [| #1.0; #2.0 |] float_us;
  assert (to_float (get float_us 0) = 0.0 && to_float (get float_us 1) = 1.0
          && to_float (get float_us 2) = 2.0)
[%%expect{|
|}]
