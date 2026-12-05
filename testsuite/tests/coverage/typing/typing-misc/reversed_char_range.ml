(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/reversed_char_range.ml, an expect test. *)

(* A character interval pattern matches the same characters whichever way
   round its bounds are written. *)

let f = function 'c'..'a' -> true | _ -> false
[%%expect.type {|
val f : char -> bool
|}]


let _ = f 'a', f 'b', f 'c', f 'd'
[%%expect.type {|

|}]

