(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

open CamlinternalOO
[%%expect.warn {|
Line 1, characters 0-19:
1 | open CamlinternalOO
    ^^^^^^^^^^^^^^^^^^^
Warning 33 [unused-open]: unused open "CamlinternalOO".
|}];;

type _ choice = Left : label choice | Right : tag choice;;
[%%expect.error {|
Line 1, characters 23-28:
1 | type _ choice = Left : label choice | Right : tag choice;;
                           ^^^^^
Error: Unbound type constructor "label"
|}]
[%%expect.warn {|
Line 1, characters 0-56:
1 | type _ choice = Left : label choice | Right : tag choice;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 34 [unused-type-declaration]: unused type "choice".
|}]
[%%expect.type {|
|}]

let f : label choice -> bool = function Left -> true;; (* warn *)
[%%expect.error {|
Line 1, characters 14-20:
1 | let f : label choice -> bool = function Left -> true;; (* warn *)
                  ^^^^^^
Error: Unbound type constructor "choice"
|}]
[%%expect.type {|
|}]
