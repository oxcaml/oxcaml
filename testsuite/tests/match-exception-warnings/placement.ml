(* TEST
 oxpect;
*)

(*****************************************************)
(* Restrict where "exception P" patterns can appear. *)
(*****************************************************)

(* should be accepted *)

let f x =
  match x () with
  | _ -> ()
  | exception _ -> ()
;;

[%%expect.type {|
val f : (unit -> 'a) -> unit
|}]
;;

let f x =
  match x () with
  | _ | exception _ -> ()
;;

[%%expect.type {|
val f : (unit -> 'a) -> unit
|}]
;;

let f x =
  match x () with
  | Arg.(Set _ | exception Bad _) -> ()
  | _ -> ()
;;

[%%expect.type {|
val f : (unit -> Arg.spec) -> unit
|}]
;;

let f x =
  match x () with
  | _ -> ()
  | (exception (_ : exn) : int) -> ()
;;

[%%expect.type {|
val f : (unit -> int) -> unit
|}]
;;

(* should be rejected *)

let f x =
  try x (); ()
  with exception _ -> ()
;;

[%%expect.error {|
File "_", line 2, characters 7-18:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | (exception _) as _pat -> ()
  | _ -> ()
;;

[%%expect.error {|
File "_", line 2, characters 4-17:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | (_, exception _, _) -> ()
;;

[%%expect.error {|
File "_", line 2, characters 8-19:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | lazy (exception _) -> ()
  | _ -> ()
;;

[%%expect.error {|
File "_", line 2, characters 9-22:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | { contents = exception _ } -> ()
;;

[%%expect.error {|
File "_", line 2, characters 17-28:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | [| exception _ |] -> ()
;;

[%%expect.error {|
File "_", line 2, characters 7-18:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | Some (exception _) -> ()
;;

[%%expect.error {|
File "_", line 2, characters 9-22:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f x =
  match x () with
  | `A (exception _) -> ()
;;

[%%expect.error {|
File "_", line 2, characters 7-20:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
;;

let f = function
  | exception _ -> ()
  | _ -> ()
;;

[%%expect.error {|
File "_", line 1, characters 4-15:
Error: Exception patterns are not allowed in this position.
|}]
[%%expect.type {|
|}]
