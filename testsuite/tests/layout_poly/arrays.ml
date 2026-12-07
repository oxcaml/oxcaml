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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair 42 43 in
  let _ = get pair 2 in
  ()
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair 42 43 in
  set pair 2 44
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #42l #43l in
  let _ = get pair 2 in
  ()
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #42l #43l in
  set pair 2 #44l
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(42, 43) #(44, 45) in
  let _ = get pair 2 in
  ()
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(42, 43) #(44, 45) in
  set pair 2 #(46, 47)
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(#42l, #43l) #(#44l, #45l) in
  let _ = get pair 2 in
  ()
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

let () =
  let poly_ mk_pair x y = [| x ; y |] in
  let pair = mk_pair #(#42l, #43l) #(#44l, #45l) in
  set pair 2 #(#46l, #47l)
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* template array of two layout variables *)

(* CR-soon jkerrigan: this will be supported in a follow-up PR. *)
let () =
  let poly_ mk_pair x y = [| #(x, y) |] in
  let pair = mk_pair #42l #43l in
  let #(x, y) = get pair 0 in
  assert (to_int32 x = 42l && to_int32 y = 43l)
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Same, but the product is external, so it takes the gc-ignorable path *)

let poly_ f (x : ('a : any separable mod external_)) (y : int32_u) =
  [| #(y, x) |]
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Interestingly, this example actually works in the non-lpoly case, since tagged
   [int]s are gc-ignorable. But lambda instantiates the template once for layout
   (value & bits32), which is not necessarily ignorable. *)
let mixed (a : #(int * int32_u)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a

[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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

(* template array of #(int32x4# * int32x4#) *)

let vector (a : #(int32x4# * int32x4#)) =
  let poly_ mk_pair x y = [| x ; y |] in
  mk_pair a a

[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* template array of unit# *)

let () =
  let poly_ mk x = ignore [| x |] in
  mk #()
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Closing over sort variables in Ptemplatearray layouts *)

external length : ('a : any separable) . 'a array -> int = "%array_length" [@@layout_poly]
external make : ('a : any separable). int -> 'a -> 'a array
  = "%makearray_dynamic" [@@layout_poly]
external blit :
  ('a : any separable). 'a array -> int -> 'a array -> int -> int -> unit
  = "%arrayblit" [@@layout_poly]
external element_size_in_bytes : ('a : any separable). 'a array -> int
  = "%array_element_size_in_bytes" [@@layout_poly]
external ignore_poly : ('a : any). 'a -> unit = "%ignore" [@@layout_poly]
[%%expect{|
external length : ('a : any separable). 'a array -> int = "%array_length"
  [@@layout_poly]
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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Parraylength *)
let () =
  let poly_ f arr =
    let poly_ g _y = length arr in
    g 0
  in
  assert (f [| #42l; #43l |] = 2)
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Pmakearray *)
let () =
  let poly_ f x =
    let poly_ g _y = ignore [| x |] in
    g 0
  in
  f #42l
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Pmakearray_dynamic *)
let () =
  let poly_ f x =
    let poly_ g _y = ignore (make 1 x) in
    g 0
  in
  f #42l
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Parrayrefs *)
let () =
  let poly_ f arr =
    let poly_ g _y = ignore_poly (get arr 0) in
    g 0
  in
  f [| #42l |]
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Parrayrefu *)
let () =
  let poly_ f arr =
    let poly_ g _y = ignore_poly (unsafe_get arr 0) in
    g 0
  in
  f [| #42l |]
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* Parray_element_size_in_bytes *)
let () =
  let poly_ f arr =
    let poly_ g _y = element_size_in_bytes arr in
    g 0
  in
  assert (f [| #42l |] = element_size_in_bytes [| #42l |])
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

|}]

(* mixed block shapes containing template arrays *)

let () =
  let poly_ f x = [ [| x |] ] in
  ignore (f #42l)
[%%expect{|
>> Fatal error: Layout_ident.of_sort_var: not a root
Uncaught exception: Misc.Fatal_error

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
Error: %makearray_dynamic_uninit can only be used for GC-ignorable arrays
       not involving tagged immediates; and arrays of unboxed numbers.
       Use %makearray instead, providing an initializer.
|}]
