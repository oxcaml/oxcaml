(* TEST
 oxpect;
*)

module F (X : sig end) = struct type t = int end;;
type t = F(Does_not_exist).t;;
[%%expect.error {|
File "_", line 1, characters 11-25:
Error: Unbound module Does_not_exist
|}]
[%%expect.type {|
|}];;
