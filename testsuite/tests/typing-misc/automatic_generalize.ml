(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* #13688 *)
type 'e opt = 'e option constraint 'e = [> `A ]
let f: unit -> [> `A] opt = fun () -> None
let x = f ()
[%%expect.type {|

type 'a opt = 'a option constraint 'a = [> `A ]
val f : unit -> [> `A ] opt
val x : [> `A ] opt
|}]
