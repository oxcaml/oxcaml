(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let f x =
  match x with
  | `A -> ()
  | exception Not_found -> ()
;;

[%%expect{|
val f : [< `A ] -> unit
|}]
