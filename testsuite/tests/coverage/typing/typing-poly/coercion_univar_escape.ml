(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/coercion_univar_escape.ml, an expect test. *)

(* [< m : 'a. 'a -> 'r > as 'r] is not a subtype of
   [< m : 'b. 'b -> < m : 'c. 'b -> 'c > >]: that would need ['r], for any
   ['a], to be a subtype of ['c], for any ['c]. Unrolling the source type
   meets the method type ['a. 'a -> 'r] again, inside its own scope, while the
   target type mentions ['b] (which ['a] stands for) in the inner method
   type. *)

let h x =
  (x : < m : 'a. 'a -> 'r > as 'r :> < m : 'b. 'b -> < m : 'c. 'b -> 'c > >)
[%%expect.error {|
File "_", line 1, characters 2-76:
Error: Type < m : 'a. 'a -> 'b > as 'b is not a subtype of
         < m : 'a. 'a -> < m : 'c. 'a -> 'c > >
       Type 'a. 'a -> < m : 'a. 'd > as 'd is not a subtype of 'c. 'a -> 'c
       The universal variable 'a would escape its scope
|}]

