(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-addressable/printing_layout_variables.ml, an expect test. *)

(* A layout variable that must be addressable is printed with [addressable],
   unless the layout around it is addressable anyway. *)

let f (x : ('a : (float64 & any) addressable)) = let _ : ('a : value) = x in ()
[%%expect.error {|
File "_", line 1, characters 57-69:
Error: This type ('a : value) should be an instance of type
         ('a0 : (float64 & '_representable_layout_1) addressable)
       The layout of 'a is (float64 & '_representable_layout_1) addressable
         because we must know concretely how to pass a function argument.
       But the layout of 'a must be a value layout
         because of the annotation on the type variable 'a.
|}]

