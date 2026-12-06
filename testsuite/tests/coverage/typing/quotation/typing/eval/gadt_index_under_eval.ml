(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/eval/gadt_index_under_eval.ml, an expect test. *)

#syntax quotations on

(* A GADT index that is an unreduced [eval]: ['c] is [<[int Weak.t]> eval],
   which reduces to [int Weak.t] ([Weak.t] is abstract and persistent). So
   ['c] and [int Weak.t] are equal, and with [string Weak.t] instead they
   are not ([Weak.t] is injective). *)

type (_, _) eq = Refl : ('a, 'a) eq
[%%expect.type {|
type (_, _) eq = Refl : ('a, 'a) eq
|}]
let f (y : 'c * 'd) (x : ('c, int Weak.t) eq) =
  ignore (y : <[ int Weak.t * int ]> eval);
  match x with Refl -> ()
[%%expect.type {|
val f : int Weak.t * int -> (int Weak.t, int Weak.t) eq -> unit
|}]

let f (y : 'c * 'd) (x : ('c, int Weak.t) eq) =
  ignore (y : <[ string Weak.t * int ]> eval);
  match x with Refl -> ()
[%%expect.error {|
File "_", line 2, characters 15-19:
Error: This pattern matches values of type (string Weak.t, string Weak.t) eq
       but a pattern was expected which matches values of type
         (string Weak.t, int Weak.t) eq
       Type string Weak.t is not compatible with type int Weak.t
       Type string is not compatible with type int
|}]

