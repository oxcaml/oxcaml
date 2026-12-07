(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

		let x = abc
;;
[%%expect.error {|
Line 1, characters 10-13:
1 | 		let x = abc
    		        ^^^
Error: Unbound value "abc"
Hint:   Did you mean "abs"?
|}]
[%%expect.type {|
|}];;
