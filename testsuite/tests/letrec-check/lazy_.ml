(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let rec a = lazy b and b = 3;;
[%%expect.error {|
Line 3, characters 12-18:
3 | let rec a = lazy b and b = 3;;
                ^^^^^^
Error: This kind of expression is not allowed as right-hand side of "let rec"
|}]
[%%expect.type {|

|}];;

let rec e = lazy (fun _ -> f) and f = ();;
[%%expect.type {|
val e : ('a -> unit) lazy_t
val f : unit
|}];;

let rec x = lazy (Lazy.force x + Lazy.force x)
  ;;
[%%expect.type {|
val x : int Lazy.t
|}];;
