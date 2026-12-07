(* TEST
 flambda2;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* This test just shows that you can't avoid the maturity checks by hiding an
   experimental layout under a product. *)
type t : void & value

[%%expect.type {|
type t : void & value
|}]
