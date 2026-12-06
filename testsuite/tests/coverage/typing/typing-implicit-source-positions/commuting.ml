(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-implicit-source-positions/commuting.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let k = fun ~(a:int) ~(a:[%call_pos])() -> a
[%%expect.type {|
val k : a:int -> a:[%call_pos] -> unit -> lexing_position
|}]

let _ = k ~a:0 ~a:Lexing.dummy_pos ()
[%%expect.type {|

|}]

(* Labels on source positions can't commute in class definitions *)
class m : a:[%call_pos] -> b:[%call_pos] -> unit -> object end =
  fun ~(b:[%call_pos]) ~(a:[%call_pos]) () -> object end
[%%expect.error {|
File "_", line 1, characters 6-56:
Error: The class type b:[%call_pos] -> a:[%call_pos] -> unit -> object  end
       is not matched by the class type
         a:[%call_pos] -> b:[%call_pos] -> unit -> object  end
|}]
