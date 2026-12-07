(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type _ t =
  Int : int -> int t | String : string -> string t | Same : 'l t -> 'l t;;
let rec f = function Int x -> x | Same s -> f s;;
type 'a tt = 'a t =
  Int : int -> int tt | String : string -> string tt | Same : 'l1 t -> 'l2 tt;;

[%%expect.error {|
Lines 1-2, characters 0-77:
1 | type 'a tt = 'a t =
2 |   Int : int -> int tt | String : string -> string tt | Same : 'l1 t -> 'l2 tt..
Error: This variant or record definition does not match that of type "'a t"
       Constructors do not match:
         "Same : 'l t -> 'l t"
       is not the same as:
         "Same : 'l1 t -> 'l2 t"
       The type "'l t" is not equal to the type "'l1 t"
       Type "'l" is not equal to type "'l1"
|}]
[%%expect.type {|
|}];;
