(* TEST
 oxpect;
*)

(* From testsuite/tests/letrec-check/lazy_.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let rec a = lazy b and b = 3
[%%expect.error {|
File "_", line 1, characters 12-18:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]
;;

let rec e = lazy (fun _ -> f) and f = ()
[%%expect.type {|
val e : ('a -> unit) lazy_t
val f : unit
|}]
;;

