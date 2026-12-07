(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module F (X : sig end) = struct type t = int end;;
type t = F(Does_not_exist).t;;
[%%expect.error {|
Line 1, characters 11-25:
1 | type t = F(Does_not_exist).t;;
               ^^^^^^^^^^^^^^
Error: Unbound module "Does_not_exist"
|}]
[%%expect.type {|
|}];;
