(* TEST
 oxpect;
*)

type t = call_pos:[%call_pos] -> unit -> unit
[%%expect {|
type t = call_pos:[%call_pos] -> unit -> unit
|}]

let f : t = fun ~(call_pos:[%call_pos]) () -> ()
[%%expect{|
val f : t
|}]

let g ~(call_pos:[%call_pos]) () = ()
[%%expect{|
val g : call_pos:[%call_pos] -> unit -> unit
|}]

let apply (f : t) = f ~call_pos:Lexing.dummy_pos ()
[%%expect {|
val apply : t -> unit
|}]

let _ = apply f
[%%expect{|

|}]

let _ = apply g
[%%expect{|

|}]

let _ = g ~call_pos:Lexing.dummy_pos ()
[%%expect{|

|}]
