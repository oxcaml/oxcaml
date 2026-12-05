(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_optional_argument.ml, an expect test. *)

(* A class applied to a labelled argument for an optional parameter gets
   the argument wrapped in [Some]. *)

class c ?(x = 0) () = object method x = x end
[%%expect.type {|
class c : ?x:int -> unit -> object method x : int end
|}]
class d = c ~x:1 ()
[%%expect.type {|
class d : c
|}]


let _ = (new d)#x
[%%expect.type {|

|}]

