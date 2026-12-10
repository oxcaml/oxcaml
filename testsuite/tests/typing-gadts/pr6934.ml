(* TEST
 oxpect;
*)

type nonrec t = A : t;;
[%%expect.error {|
File "_", line 1, characters 16-21:
Error: GADT case syntax cannot be used in a nonrec block.
|}]
[%%expect.type {|
|}]
