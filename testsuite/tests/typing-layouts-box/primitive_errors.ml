(* TEST
 flags = "-extension layouts_alpha -extension simd -extension layout_poly_alpha";
 { expect; expect.opt; }
*)

(* Layouts that [%box] and [%unbox] reject. *)

external box : ('a : any). ('a[@local_opt]) -> ('a box[@local_opt]) = "%box" [@@layout_poly]
external unbox : ('a : any). ('a box[@local_opt]) -> ('a[@local_opt]) = "%unbox" [@@layout_poly]
[%%expect{|
external box : ('a : any). ('a [@local_opt]) -> ('a box [@local_opt])
  = "%box" [@@layout_poly]
external unbox : ('a : any). ('a box [@local_opt]) -> ('a [@local_opt])
  = "%unbox" [@@layout_poly]
|}]

(* Check the mixed block prefix when (un)boxing. *)
type ('a : any) pair = #('a * 'a)
type large = #(string pair pair pair pair pair pair pair pair * float#)
[%%expect{|
type ('a : any) pair = #('a * 'a)
type large = #(string pair pair pair pair pair pair pair pair * float#)
|}]

let too_large (x : large) = box x
[%%expect{|
Line 1, characters 28-33:
1 | let too_large (x : large) = box x
                                ^^^^^
Error: Mixed blocks may contain at most 254 value fields prior to the flat suffix, but this one contains 256.
|}]

let read_large (x : large box) : large = unbox x
[%%expect{|
Line 1, characters 41-48:
1 | let read_large (x : large box) : large = unbox x
                                             ^^^^^^^
Error: Mixed blocks may contain at most 254 value fields prior to the flat suffix, but this one contains 256.
|}]

(* Check the shape even in templates that are never instantiated. *)
let poly_ never_instantiated (_ : 'a) (x : large) = box x
[%%expect{|
Line 1, characters 52-57:
1 | let poly_ never_instantiated (_ : 'a) (x : large) = box x
                                                        ^^^^^
Error: Mixed blocks may contain at most 254 value fields prior to the flat suffix, but this one contains 256.
|}]

(* But don't eagerly check parts of the shape that depend on the template
   parameter: this is fine at ['a : value]. *)
let poly_ depends_on_param
    (x : #(string pair pair pair pair pair pair pair pair * 'a)) = box x
[%%expect{|
val poly_ depends_on_param :
  #(string pair pair pair pair pair pair pair pair * 'a) ->
  string pair pair pair pair pair pair pair pair * 'a = <lpoly>
|}]

(* Instantiating such a template checks the instantiated shape. *)
let instantiated_at_value
    (x : #(string pair pair pair pair pair pair pair pair * string)) =
  let poly_ depends_on_param
      (x : #(string pair pair pair pair pair pair pair pair * _)) = box x
  in
  depends_on_param x
[%%expect{|
val instantiated_at_value :
  #(string pair pair pair pair pair pair pair pair * string) ->
  string pair pair pair pair pair pair pair pair * string = <fun>
|}]

let instantiated_at_float (x : large) =
  let poly_ depends_on_param
      (x : #(string pair pair pair pair pair pair pair pair * _)) = box x
  in
  depends_on_param x
[%%expect{|
Line 3, characters 68-73:
3 |       (x : #(string pair pair pair pair pair pair pair pair * _)) = box x
                                                                        ^^^^^
Error: Mixed blocks may contain at most 254 value fields prior to the flat suffix, but this one contains 256.
|}]

(* [box] and [unbox] cannot be used on vectors. We only test that [vec128]s
   error, since the error behavior for larger vectors and masks is platform
   specific. *)
let box_vec128 (x : int64x2#) = box x
[%%expect{|
Line 1, characters 32-37:
1 | let box_vec128 (x : int64x2#) = box x
                                    ^^^^^
Error: The "%box" primitive cannot be used on vectors or masks.
|}]

let unbox_vec128 (x : int64x2) : int64x2# = unbox x
[%%expect{|
Line 1, characters 44-51:
1 | let unbox_vec128 (x : int64x2) : int64x2# = unbox x
                                                ^^^^^^^
Error: The "%unbox" primitive cannot be used on vectors or masks.
|}]

(* The check also happens when a layout-polymorphic function is instantiated
   with a vector. *)
let box_poly_vec128 (x : int64x2#) =
  let poly_ box_poly x = box x in
  box_poly x
[%%expect{|
Line 2, characters 25-30:
2 |   let poly_ box_poly x = box x in
                             ^^^^^
Error: The "%box" primitive cannot be used on vectors or masks.
|}]

(* A known vector layout is already addressable, so these use ordinary
   record operations even with [inherit]. *)
type ('a : any) box_structural = { inherit b : 'a }
[%%expect{|
type ('a : any) box_structural = { inherit b : 'a; }
|}]

let make_vec (x : int64x2#) = { b = x }
[%%expect{|
val make_vec : int64x2# -> int64x2# box_structural = <fun>
|}]

let get_vec_field (r : int64x2# box_structural) = r.b
[%%expect{|
val get_vec_field : int64x2# box_structural -> int64x2# = <fun>
|}]

let get_vec_match ({ b } : int64x2# box_structural) = b
[%%expect{|
val get_vec_match : int64x2# box_structural -> int64x2# = <fun>
|}]

(* A bare layout variable still needs to use the box primitives,
   so these get rejected at specialization time. *)
let get_vec (r : int64x2# box_structural) =
  let poly_ get r = r.b in
  get r
[%%expect{|
Line 2, characters 20-23:
2 |   let poly_ get r = r.b in
                        ^^^
Error: The "%unbox" primitive cannot be used on vectors or masks.
|}]

type contains_vector = { mutable v : int64x4#; u : unit# }
let box_contains_vector (x : contains_vector#) = box x
let unbox_contains_vector (x : contains_vector) : contains_vector# = unbox x
[%%expect{|
type contains_vector = { mutable v : int64x4#; u : unit#; }
val box_contains_vector : contains_vector# -> contains_vector = <fun>
val unbox_contains_vector : contains_vector -> contains_vector# = <fun>
|}]

type contains_mask = { mutable m : mask#; u : unit# }
let box_contains_mask (x : contains_mask#) = box x
let unbox_contains_mask (x : contains_mask) : contains_mask# = unbox x
[%%expect{|
type contains_mask = { mutable m : mask#; u : unit#; }
val box_contains_mask : contains_mask# -> contains_mask = <fun>
val unbox_contains_mask : contains_mask -> contains_mask# = <fun>
|}]
