(* TEST
 oxpect;
*)

(* Messages look as in expect tests: lines are numbered from the item's
   first line, the source is quoted, and an item's messages are separated by
   blank lines. *)

let u () = let a = 1 in let b = 2 in 3
[%%expect.warn {|
Line 1, characters 15-16:
1 | let u () = let a = 1 in let b = 2 in 3
                   ^
Warning 26 [unused-var]: unused variable "a".

Line 1, characters 28-29:
1 | let u () = let a = 1 in let b = 2 in 3
                                ^
Warning 26 [unused-var]: unused variable "b".
|}]

let s = "abc\
   def" + 1
[%%expect.error {|
Lines 1-2, characters 8-7:
1 | ........"abc\
2 |    def"....
Error: This constant has type "string" but an expression was expected of type
         "int"
|}]

module D : sig val x : int [@@deprecated "no"] end = struct let x = 1 end

let w = D.x
[%%expect.warn {|
Line 1, characters 8-11:
1 | let w = D.x
            ^^^
Alert deprecated: D.x
no
|}]
