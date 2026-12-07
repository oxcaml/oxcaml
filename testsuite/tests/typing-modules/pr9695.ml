(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

module Test (S : sig module type S end) (M : S.S) =
  struct open M (* should not succeed silently *) end
[%%expect.error {|
Line 4, characters 14-15:
4 |   struct open M (* should not succeed silently *) end
                  ^
Error: The module "M" is of abstract type "S.S", it cannot be opend
|}]
[%%expect.type {|

|}]
