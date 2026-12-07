(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* #13688 *)
type 'e opt = 'e option constraint 'e = [> `A ]
let f: unit -> [> `A] opt = fun () -> None
let x = f ()
[%%expect.type {|
val x : [> `A ] opt
|}]
