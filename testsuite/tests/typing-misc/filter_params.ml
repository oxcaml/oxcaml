(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a, 'b) t constraint 'a = 'b
[%%expect{|
type ('b, 'a) t constraint 'a = 'b
|}]
