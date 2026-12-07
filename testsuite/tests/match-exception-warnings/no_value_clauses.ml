(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let test f =
  match f () with exception Not_found -> ()
;;
[%%expect.error {|
Line 4, characters 2-43:
4 |   match f () with exception Not_found -> ()
      ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: None of the patterns in this "match" expression match values.
|}]
[%%expect.type {|

|}]
;;
