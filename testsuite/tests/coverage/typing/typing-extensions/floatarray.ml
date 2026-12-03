(* TEST
   oxpect;
*)

(* From testsuite/tests/typing-extensions/floatarray.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let x = ([|1.; 2.|] : floatarray)
[%%expect.type {|
val x : floatarray
|}]
;;


let f (a : floatarray) = match a with [|x|] -> x | _ -> assert false
[%%expect.type {|
val f : floatarray -> float
|}]
;;


