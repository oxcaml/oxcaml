(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-extensions/iarray.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(** Create some immutable and mutable arrays *)

let iarray  : int   iarray = [|1;2;3;4;5|]
[%%expect.type {|
val iarray : int iarray
|}]
let ifarray : float iarray = [|1.5;2.5;3.5;4.5;5.5|]
[%%expect.type {|
val ifarray : float iarray
|}]

let marray  : int   array = [|1;2;3;4;5|]
[%%expect.type {|
val marray : int array
|}]
let mfarray : float array = [|1.5;2.5;3.5;4.5;5.5|]
[%%expect.type {|
val mfarray : float array
|}]

;;

(** Pattern-match on some immutable arrays, and check the typing of array
    patterns, both mutable and immutable *)

match iarray with
| [||]          -> "empty"
| [|1;2;3;4;5|] -> "1--5"
| _             -> "who knows?"
;;
;;

