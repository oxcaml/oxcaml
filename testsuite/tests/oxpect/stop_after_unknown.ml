(* TEST
 oxpect;
*)

(* Other values are rejected. *)
[@@@oxpect.stop_after "parsing"]
[%%expect.error {|
Line 1, characters 0-32:
1 | [@@@oxpect.stop_after "parsing"]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: oxpect.stop_after must be "typing", "lambda" or "backend"
|}]

let x = 1
