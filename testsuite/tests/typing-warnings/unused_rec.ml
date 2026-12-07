(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

[@@@ocaml.warning "+39"]

let rec f () = 3;;
[%%expect.warn {|
Line 5, characters 8-9:
5 | let rec f () = 3;;
            ^
Warning 39 [unused-rec-flag]: unused rec flag.
|}]
[%%expect.type {|
val f : unit -> int
|}];;

let[@warning "-39"] rec g () = 3;;
[%%expect.type {|
val g : unit -> int
|}];;

let[@warning "+39"] rec h () = 3;;
[%%expect.warn {|
Line 1, characters 24-25:
1 | let[@warning "+39"] rec h () = 3;;
                            ^
Warning 39 [unused-rec-flag]: unused rec flag.
|}]
[%%expect.type {|
val h : unit -> int
|}];;

[@@@ocaml.warning "-39"]

let rec f () = 3;;
[%%expect.type {|
val f : unit -> int
|}];;

let[@warning "-39"] rec g () = 3;;
[%%expect.type {|
val g : unit -> int
|}];;

let[@warning "+39"] rec h () = 3;;
[%%expect.warn {|
Line 1, characters 24-25:
1 | let[@warning "+39"] rec h () = 3;;
                            ^
Warning 39 [unused-rec-flag]: unused rec flag.
|}]
[%%expect.type {|
val h : unit -> int
|}];;
