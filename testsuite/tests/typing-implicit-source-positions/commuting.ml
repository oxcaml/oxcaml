(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let pos_a : lexing_position = {Lexing.dummy_pos with pos_fname = "a"};;
let pos_b : lexing_position = {Lexing.dummy_pos with pos_fname = "b"};;
[%%expect.type {|
val pos_a : lexing_position
val pos_b : lexing_position
|}]

let f = fun ~(a:[%call_pos]) ~(b:[%call_pos]) () -> a, b
[%%expect.type {|
val f :
  a:[%call_pos] -> b:[%call_pos] -> unit -> lexing_position * lexing_position
|}]

let _ = f ~b:pos_b ~a:pos_a () ;;
[%%expect.type {|
- : lexing_position * lexing_position
|}]

(* Partial application *)
let x = f ~b:pos_b ;;
let y = x ~a:pos_a ;;
let z = y () ;;
[%%expect.type {|
val x : a:[%call_pos] -> unit -> lexing_position * lexing_position
val y : unit -> lexing_position * lexing_position
val z : lexing_position * lexing_position
|}]

let g = fun ~(a:[%call_pos]) ?(c = 0) ~(b:[%call_pos]) () -> a, b, c
[%%expect.type {|
val g :
  a:[%call_pos] ->
  ?c:int -> b:[%call_pos] -> unit -> lexing_position * lexing_position * int
|}]

let _ = g ~b:pos_b ~a:pos_a () ;;
[%%expect.type {|
- : lexing_position * lexing_position * int
|}]

let h = fun ~(a:[%call_pos]) ~(b:int) () -> a, b
[%%expect.type {|
val h : a:[%call_pos] -> b:int -> unit -> lexing_position * int
|}]

let _ = h ~b:0 ~a:pos_a ();;
[%%expect.type {|
- : lexing_position * int
|}]

let k = fun ~(a:int) ~(a:[%call_pos])() -> a
[%%expect.type {|
val k : a:int -> a:[%call_pos] -> unit -> lexing_position
|}]

let _ = k ~a:Lexing.dummy_pos ~a:0 ();;
[%%expect.error {|
Line 1, characters 13-29:
1 | let _ = k ~a:Lexing.dummy_pos ~a:0 ();;
                 ^^^^^^^^^^^^^^^^
Error: The value "Lexing.dummy_pos" has type "Lexing.position" = "lexing_position"
       but an expression was expected of type "int"
|}]
[%%expect.type {|
|}]

let _ = k ~a:0 ~a:Lexing.dummy_pos ();;
[%%expect.type {|
- : Lexing.position
|}]

(* Labels on source positions can't commute in definitions *)
let m : a:[%call_pos] -> b:[%call_pos] -> unit -> unit = fun ~(b:[%call_pos]) ~(a:[%call_pos]) () -> ()
[%%expect.error {|
Line 1, characters 57-103:
1 | let m : a:[%call_pos] -> b:[%call_pos] -> unit -> unit = fun ~(b:[%call_pos]) ~(a:[%call_pos]) () -> ()
                                                             ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This function should have type
         "a:[%call_pos] -> b:[%call_pos] -> unit -> unit"
       but its first argument is "~(b:[%call_pos])" instead of "~(a:[%call_pos])"
|}]
[%%expect.type {|
|}]

(* Object system *)

class c ~(a : [%call_pos]) ~(b : [%call_pos]) () =
  object 
    method x = a, b
  end
[%%expect.type {|
class c :
  a:[%call_pos] ->
  b:[%call_pos] ->
  unit -> object method x : lexing_position * lexing_position end
|}]

(* Object system partial application *)
let x = new c ~b:pos_b ;;
let y = x ~a:pos_a ;;
let a, b = (y ())#x ;;
[%%expect.type {|
val x : a:[%call_pos] -> unit -> c
val y : unit -> c
val a : lexing_position
val b : lexing_position
|}]

(* Labels on source positions can't commute in class definitions *)
class m : a:[%call_pos] -> b:[%call_pos] -> unit -> object end =
  fun ~(b:[%call_pos]) ~(a:[%call_pos]) () -> object end
[%%expect.error {|
Line 2, characters 6-56:
2 |   fun ~(b:[%call_pos]) ~(a:[%call_pos]) () -> object end
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The class type b:[%call_pos] -> a:[%call_pos] -> unit -> object  end
       is not matched by the class type
         a:[%call_pos] -> b:[%call_pos] -> unit -> object  end
|}]
[%%expect.type {|
|}]

(* [%call_pos] is distinct from lexing_position *)
class c :
  a:lexing_position -> b:[%call_pos] -> unit -> object
    method x : lexing_position * lexing_position
  end = fun ~(a : [%call_pos]) ~b () -> object
    method x = a, b
  end
[%%expect.error {|
Lines 4-6, characters 12-5:
4 | ............~(a : [%call_pos]) ~b () -> object
5 |     method x = a, b
6 |   end
Error: The class type
         a:[%call_pos] -> b:'b -> unit -> object method x : 'a * 'b end
       is not matched by the class type
         a:lexing_position ->
         b:[%call_pos] ->
         unit -> object method x : lexing_position * lexing_position end
|}]
[%%expect.type {|
|}]

