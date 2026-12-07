(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type nonrec t = A : t;;
[%%expect.error {|
Line 3, characters 16-21:
3 | type nonrec t = A : t;;
                    ^^^^^
Error: GADT case syntax cannot be used in a "nonrec" block.
|}]
[%%expect.type {|

|}]
