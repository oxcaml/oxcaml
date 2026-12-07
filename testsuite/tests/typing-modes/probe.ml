(* TEST
    oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* probe can refer to local,nonportable,once values *)

let f (x @ local nonportable once) =
    [%probe "a" (let _ = x in ())]
[%%expect.type {|

val f : 'a @ local once -> unit
|}]
