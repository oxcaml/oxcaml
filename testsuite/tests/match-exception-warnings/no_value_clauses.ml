(* TEST
 oxpect;
*)

let test f =
  match f () with exception Not_found -> ()
;;

[%%expect.error {|
File "_", line 1, characters 2-43:
Error: None of the patterns in this match expression match values.
|}]
[%%expect.type {|
|}]
;;
