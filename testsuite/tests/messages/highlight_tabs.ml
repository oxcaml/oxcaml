(* TEST
 oxpect;
*)

		let x = abc
;;
[%%expect.error {|
File "_", line 1, characters 10-13:
Error: Unbound value abc
Hint:   Did you mean abs?
|}]
[%%expect.type {|
|}];;
