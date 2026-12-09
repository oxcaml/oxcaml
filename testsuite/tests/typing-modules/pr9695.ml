(* TEST
 oxpect;
*)

module Test (S : sig module type S end) (M : S.S) =
  struct open M (* should not succeed silently *) end
[%%expect.error {|
File "_", line 1, characters 14-15:
Error: The module M is of abstract type S.S, it cannot be opend
|}]
[%%expect.type {|
|}]
