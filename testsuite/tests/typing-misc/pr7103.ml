(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type 'a t
type a

let f : < .. > t -> unit = fun _ -> ();;

let g : [< `b] t -> unit = fun _ -> ();;

let h : [> `b] t -> unit = fun _ -> ();;
[%%expect.type {|
type 'a t
type a
val f : < .. > t -> unit
val g : [< `b ] t -> unit
val h : [> `b ] t -> unit
|}];;

let _ = fun (x : a t) -> f x;;
[%%expect.error {|
Line 1, characters 27-28:
1 | let _ = fun (x : a t) -> f x;;
                               ^
Error: The value "x" has type "a t" but an expression was expected of type
         "< .. > t"
       Type "a" is not compatible with type "< .. >"
|}]
[%%expect.type {|
|}];;

let _ = fun (x : a t) -> g x;;
[%%expect.error {|
Line 1, characters 27-28:
1 | let _ = fun (x : a t) -> g x;;
                               ^
Error: The value "x" has type "a t" but an expression was expected of type
         "[< `b ] t"
       Type "a" is not compatible with type "[< `b ]"
|}]
[%%expect.type {|
|}];;

let _ = fun (x : a t) -> h x;;
[%%expect.error {|
Line 1, characters 27-28:
1 | let _ = fun (x : a t) -> h x;;
                               ^
Error: The value "x" has type "a t" but an expression was expected of type
         "[> `b ] t"
       Type "a" is not compatible with type "[> `b ]"
|}]
[%%expect.type {|
|}];;
