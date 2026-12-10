(* TEST
 oxpect;
*)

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
File "_", line 3, characters 6-20:
Error: The type abbreviation d is cyclic:
         d = d * d,
         d * d contains d
|}]
[%%expect.type {|
|}];;
