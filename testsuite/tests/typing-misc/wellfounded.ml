(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* PR#6768 *)

type _ prod = Prod : ('a * 'y) prod;;

let f : type t. t prod -> _ = function Prod ->
  let module M =
    struct
      type d = d * d
    end
  in ()
;;
[%%expect.error {|
Line 10, characters 6-20:
10 |       type d = d * d
           ^^^^^^^^^^^^^^
Error: The type abbreviation "d" is cyclic:
         "d" = "d * d",
         "d * d" contains "d"
|}]
[%%expect.type {|

type _ prod = Prod : ('a * 'y) prod
|}];;
