(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

		let x = abc
;;
[%%expect.error {|
Line 3, characters 10-13:
3 | 		let x = abc
    		        ^^^
Error: Unbound value "abc"
Hint:   Did you mean "abs"?
|}]
[%%expect.type {|

|}];;
