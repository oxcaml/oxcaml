(* TEST
 flags = "-extension runtime_metaprogramming -extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/eval/eval_reduction_formers.ml, an expect test. *)

#syntax quotations on

(* [eval] reduces under boxes, unboxed tuples and polymorphic methods. *)

let f (x : <[ int box ]> eval) = x

let f (x : <[ #(int * string) ]> eval) = x

let f (x : <[ < m : 'a. 'a -> 'a > ]> eval) = x


(* CR-someday: the row variable of an open object type isn't generalized. *)
let f (x : <[ < m : int; .. > ]> eval) = x
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression,
       <[< m : int; .. > as '_weak1]> eval -> <['_weak1]> eval,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]

