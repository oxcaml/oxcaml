(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 flags = "-extension layouts_alpha";
 {
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]
(* CR layouts v3: This test is in [layouts_alpha] just because it is about
   [or_null].  Once [or_null] is appropriately mature, it can be folded into the
   other test file.  Note also that the test involves the nullability of [any],
   which is currently different between [alpha] and [beta], so the test may need
   to be adjusted. *)

(***********************************)
(* Test 1: nullability of products *)

(* In earlier versions we thought the nullability of a product should be the
   meet of its elements.  We've now realized it should be the join, at least for
   now.  This test shows the current behavior. *)

(* Should be allowed *)
type t1 : any mod non_null separable
type t2 : value
type t3 : any mod non_null separable = #(t1 * t2);;
[%%expect.type {|
type t1 : any separable non_null
type t2
type t3 = #(t1 * t2)
|}]

type t1 : any mod non_null separable
type t2 : value
type t3 : any & value mod non_null separable = #(t1 * t2);;
[%%expect.type {|
type t1 : any separable non_null
type t2
type t3 = #(t1 * t2)
|}]

type t1 : any mod non_null separable
type t2 : value
type t3 : (any mod non_null separable) & (value mod non_null separable) = #(t1 * t2);;
[%%expect.type {|
type t1 : any separable non_null
type t2
type t3 = #(t1 * t2)
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : any & (any mod non_null separable) = #(t1 * t2);;
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #(t1 * t2)
|}]

(* Should be allowed -- any 2+ element product is non-null. *)
type t1 : any
type t2 : any mod non_null separable
type t3 : any mod non_null separable = #(t1 * t2);;
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #(t1 * t2)
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : any & any mod non_null separable = #(t1 * t2);;
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #(t1 * t2)
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : any & (any mod non_null separable) = #(t1 * t2);;
type t4 : (any mod non_null) & (any mod non_null separable) = #(t1 * t2);;
[%%expect.error {|
Line 4, characters 0-72:
4 | type t4 : (any mod non_null) & (any mod non_null separable) = #(t1 * t2);;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "#(t1 * t2)" is any & any separable non_null
         because it is an unboxed tuple.
       But the layout of type "#(t1 * t2)" must be a sublayout of
           any non_null & any separable non_null
         because of the definition of t4 at line 4, characters 0-72.
|}]
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #(t1 * t2)
|}]
type t5 : (any mod separable) & (any mod non_null separable) = #(t1 * t2);;
[%%expect.error {|
Line 1, characters 0-73:
1 | type t5 : (any mod separable) & (any mod non_null separable) = #(t1 * t2);;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "#(t1 * t2)" is any & any separable non_null
         because it is an unboxed tuple.
       But the layout of type "#(t1 * t2)" must be a sublayout of
           any separable & any separable non_null
         because of the definition of t5 at line 1, characters 0-73.
|}]
[%%expect.type {|
|}]
