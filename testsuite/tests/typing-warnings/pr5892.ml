(* TEST
 flags = " -w +A -strict-sequence ";
 oxpect;
*)

open CamlinternalOO
[%%expect.warn {|
File "_", line 1, characters 0-19:
Warning 33 [unused-open]: unused open CamlinternalOO.
|}];;

type _ choice = Left : label choice | Right : tag choice;;
[%%expect.error {|
File "_", line 1, characters 23-28:
Error: Unbound type constructor label
|}]
[%%expect.warn {|
File "_", line 1, characters 0-56:
Warning 34 [unused-type-declaration]: unused type choice.
|}]
[%%expect.type {|
|}]

let f : label choice -> bool = function Left -> true;; (* warn *)
[%%expect.error {|
File "_", line 1, characters 14-20:
Error: Unbound type constructor choice
|}]
[%%expect.type {|
|}]
