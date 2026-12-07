(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type nonrec t = A : t;;
[%%expect.error {|
Line 1, characters 16-21:
1 | type nonrec t = A : t;;
                    ^^^^^
Error: GADT case syntax cannot be used in a "nonrec" block.
|}]
[%%expect.type {|
|}]
