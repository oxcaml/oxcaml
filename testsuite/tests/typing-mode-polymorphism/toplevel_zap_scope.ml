(* TEST
 flags = "-extension unique -extension mode_polymorphism_alpha -extension mode_polymorphism_printing";
 oxpect;
*)
[@@@oxpect.stop_after "typing"];;

(* Makes sure that top-level zapping is accurate *)

fun x -> x;;
[%%expect.type {|
- : 'a @ [< 'm] -> 'a @ [> 'm]
|}]
