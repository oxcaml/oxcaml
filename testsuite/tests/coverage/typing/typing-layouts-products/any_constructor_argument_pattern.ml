(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-products/any_constructor_argument_pattern.ml, an expect test. *)

(* An unboxed record pattern at a type with a field that isn't representable,
   as the argument of a constructor whose argument has layout [any]. *)
type ('a : any) r = #{ x : 'a }
[%%expect.type {|
type ('a : any) r = #{ x : 'a; }
|}]
type ('a : any) v = A of 'a
[%%expect.type {|
type ('a : any) v = A of 'a
|}]


let f (type a : any) (x : a r v) = match x with A #{ x = _ } -> ()
[%%expect.error {|
File "_", line 1, characters 50-60:
Error: Unboxed record element types must have a representable layout.
       The layout of a is any
         because of the annotation on the abstract type declaration for a.
       But the layout of a must be representable
         because it's the type of a field in a record being projected from.
|}]

