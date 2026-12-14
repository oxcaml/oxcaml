(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Shadowing *)

type lexing_position = int
[%%expect{|
type lexing_position = int
|}]

(* src_pos works *)
let f ~(call_pos:[%call_pos]) () = ();;
[%%expect{|
val f : call_pos:[%call_pos] -> unit -> unit
|}]

let _ = f ~call_pos:Lexing.dummy_pos () ;;
[%%expect{|
- : unit
|}]

(* new type works *)
let h (x : lexing_position) = x ;;
[%%expect{|
val h : lexing_position -> lexing_position
|}]

let _ = h 5;;
[%%expect {|
- : lexing_position
|}]

(* Works with class parameters *)
class c ~(call_pos : [%call_pos]) () = object end

[%%expect {|
class c : call_pos:[%call_pos] -> unit -> object  end
|}]

let _ = new c ~call_pos:Lexing.dummy_pos ();;

[%%expect{|
- : c
|}]

(* Works with object method parameters *)
let o = object
   method m ~(call_pos : [%call_pos]) () = ()
end

[%%expect {|
val o : < m : call_pos:[%call_pos] -> unit -> unit >
|}]

let _ = o#m ~call_pos:Lexing.dummy_pos ()

[%%expect{|
- : unit
|}]
