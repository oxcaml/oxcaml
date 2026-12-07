(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let f x =
  match x with
  | `A -> ()
  | exception Not_found -> ()
;;
[%%expect.type {|

val f : [< `A ] -> unit
|}]
