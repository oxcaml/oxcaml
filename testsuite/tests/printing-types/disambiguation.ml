(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type 'a x = private [> `x] as 'a;;
[%%expect.error {|
Line 1:
Error: Type declarations do not match:
         type !'a x = private [> `x ] constraint 'a = 'a x
       is not included in
         type 'a x
       Their parameters differ:
       The type "'b x as 'b" is not equal to the type "'a"
|}]
[%%expect.principal {|
Line 1:
Error: Type declarations do not match:
         type !'a x = private 'a constraint 'a = [> `x ]
       is not included in
         type 'a x
       Their parameters differ:
       The type "[> `x ]" is not equal to the type "'a"
|}];;


type int;;
[%%expect.type {|
type int
|}];;

let x = 0;;
[%%expect.type {|
val x : int/2
|}];;


type float;;
[%%expect.type {|
type float
|}];;

0.;;
[%%expect.type {|
- : float/2
|}];;
