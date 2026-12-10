(* TEST
 oxpect;
*)

let f x =
  match x with
  | _ -> ()
  | exception _ -> .
;;

[%%expect.error {|
File "_", line 3, characters 14-15:
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: _
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x with
  | _ -> ()
  | None | exception _ -> .
;;

[%%expect.error {|
File "_", line 3, characters 21-22:
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: _
|}]
[%%expect.type {|
|}]
;;


let f x =
  match x with
  | _ -> ()
  | exception Not_found | None -> .
;;


[%%expect.error {|
File "_", line 3, characters 14-23:
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: Not_found
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x with
  | _ | exception _ -> ()
  | exception Not_found -> .
;;

[%%expect.type {|
val f : 'a -> unit
|}]
;;
