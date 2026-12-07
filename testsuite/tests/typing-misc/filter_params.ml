(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type ('a, 'b) t constraint 'a = 'b
[%%expect.type {|

type ('b, 'a) t constraint 'a = 'b
|}]
