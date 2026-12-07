(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type t = call_pos:[%call_pos] -> unit -> unit

[%%expect.type {|
type t = call_pos:[%call_pos] -> unit -> unit
|}]

let f : t = fun ~(call_pos:[%call_pos]) () -> ()

[%%expect.type {|
val f : t
|}]

let g ~(call_pos:[%call_pos]) () = ()

[%%expect.type {|
val g : call_pos:[%call_pos] -> unit -> unit
|}]

let apply (f : t) = f ~call_pos:Lexing.dummy_pos () ;;
[%%expect.type {|
val apply : t -> unit
|}]

let _ = apply f ;;
[%%expect.type {|
- : unit
|}]

let _ = apply g ;;
[%%expect.type {|
- : unit
|}]

let _ = g ~call_pos:Lexing.dummy_pos () ;;
[%%expect.type {|
- : unit
|}]
