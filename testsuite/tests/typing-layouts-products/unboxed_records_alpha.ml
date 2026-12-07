(* TEST
 flambda2;
 include stdlib_upstream_compatible;
 flags = "-extension layouts_alpha";
 {
   oxpect;
 }
*)
[@@@oxpect.stop_after "lambda"]

(*****************************)
(* Unboxed records with void *)

type t_void  : void

type ('a : void) t = #{ x : 'a ; y : t_void }
[%%expect.type {|
type t_void : void
type ('a : void) t = #{ x : 'a; y : t_void; }
|}]

type t = { x : t_void } [@@unboxed]
[%%expect.type {|
type t = { x : t_void; } [@@unboxed]
|}]

type bad : void = #{ bad : bad }
[%%expect.error {|
Line 1, characters 0-32:
1 | type bad : void = #{ bad : bad }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The definition of "bad" is recursive without boxing:
         "bad" contains "bad"
|}]
[%%expect.type {|
|}]

type ('a : void) bad  = #{ bad : 'a bad ; u : 'a}
[%%expect.error {|
Line 1, characters 0-49:
1 | type ('a : void) bad  = #{ bad : 'a bad ; u : 'a}
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The definition of "bad" is recursive without boxing:
         "'a bad" contains "'a bad"
|}]
[%%expect.type {|
|}]

(******************************************************************************)
(* The below is adapted from
   [testsuite/tests/typing-layouts-products/basics_alpha.ml]. *)

type t1 : any mod non_null separable
type t2 : value
type t3 : any mod non_null separable = #{ t1 : t1 ; t2 : t2};;
[%%expect.type {|
type t1 : any separable non_null
type t2
type t3 = #{ t1 : t1; t2 : t2; }
|}]

type t1 : any mod non_null separable
type t2 : value
type t3 : any & value mod non_null separable = #{ t1 : t1 ; t2 : t2};;
[%%expect.type {|
type t1 : any separable non_null
type t2
type t3 = #{ t1 : t1; t2 : t2; }
|}]

type t1 : any mod non_null separable
type t2 : value
type t3 : (any mod non_null separable) & (value mod non_null separable) = #{ t1 : t1 ; t2 : t2};;
[%%expect.type {|
type t1 : any separable non_null
type t2
type t3 = #{ t1 : t1; t2 : t2; }
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : any & (any mod non_null separable) = #{ t1 : t1 ; t2 : t2 };;
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #{ t1 : t1; t2 : t2; }
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : any mod non_null separable = #{ t1 : t1 ; t2 : t2 };;
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #{ t1 : t1; t2 : t2; }
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : any & any mod non_null separable = #{ t1 : t1 ; t2 : t2 };;
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
type t3 = #{ t1 : t1; t2 : t2; }
|}]

type t1 : any
type t2 : any mod non_null separable
type t3 : (any mod non_null separable) & (any mod non_null separable) = #{ t1 : t1 ; t2 : t2 };;
[%%expect.error {|
Line 3, characters 0-94:
3 | type t3 : (any mod non_null separable) & (any mod non_null separable) = #{ t1 : t1 ; t2 : t2 };;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The layout of type "t3" is any & any separable non_null
         because it is an unboxed record.
       But the layout of type "t3" must be a sublayout of
           any separable non_null & any separable non_null
         because of the annotation on the declaration of the type t3.
|}]
[%%expect.type {|
type t1 : any
type t2 : any separable non_null
|}]

type ur1 = #{ a : int64_u; b : float# }
and ur4 = #{ a : ur1 }
[%%expect.type {|
type ur1 = #{ a : int64_u; b : float#; }
and ur4 = #{ a : ur1; }
|}]
