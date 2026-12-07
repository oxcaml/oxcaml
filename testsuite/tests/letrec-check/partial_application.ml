(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let f ~x:_ ~y:_ ~z:_ = ();;
[%%expect.type {|
val f : x:'a -> y:'b -> z:'c -> unit
|}];;

(* Passing self immediately: forbidden *)
let rec x = f ~x;;
[%%expect.error {|
Line 1, characters 12-16:
1 | let rec x = f ~x;;
                ^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

(* Passing self after an omitted argument: allowed *)
let rec y = f ~y;;
[%%expect.type {|
val y : x:'a -> z:'b -> unit
|}];;

(* Passing self immediately: forbidden even if other arguments are omitted *)
let rec x = f ~x ~z:0;;
[%%expect.error {|
Line 1, characters 12-21:
1 | let rec x = f ~x ~z:0;;
                ^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
|}];;

(* Calling self: allowed if the first argument is omitted *)
let g ~omitted ~given = fun ~given:_ -> given ~omitted
let rec f : omitted:_ -> given:_ -> _ = g ~given:(f ~given:0);;
[%%expect.type {|
val g : omitted:'a -> (given:(omitted:'a -> 'b) -> (given:'c -> 'b)) @ local
val f : omitted:'a -> given:int -> 'b
|}];;

(* Calling self: forbidden if the first argument is passed *)
let g ~omitted_g ~given = fun ~omitted_f:_ ~given:_ -> given ~omitted_f:()
let rec f : omitted_g:_ -> omitted_f:_ -> given:_ -> _ =
  g ~given:(f ~omitted_g:() ~given:0);;
[%%expect.error {|
Line 3, characters 2-37:
3 |   g ~given:(f ~omitted_g:() ~given:0);;
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|
val g :
  omitted_g:'a ->
  given:(omitted_f:unit -> 'b) -> omitted_f:'c -> given:'d -> 'b
|}];;
