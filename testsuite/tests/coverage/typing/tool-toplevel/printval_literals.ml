(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/tool-toplevel/printval_literals.ml, an expect test. *)

(* The toplevel prints values as literals that denote them. *)

(* Special floats are printed as the identifiers that denote them. *)
let x = 0. /. 0., 1. /. 0., -1. /. 0.
[%%expect.type {|
val x : float * float * float
|}]


(* A float is printed with as many digits as it needs, up to 18. *)
let x = 0.1, 1.00000000000001, 0.1 +. 0.2
[%%expect.type {|
val x : float * float * float
|}]


(* In strings, quotes, backslashes and control characters are escaped. *)
let x = "\"\\\n\t\r\b\001\127"
[%%expect.type {|
val x : string
|}]


(* Negative numbers and bytes are parenthesized as constructor arguments. *)
let x =
  Some (-1s), Some (-1S), Some (-1l), Some (-1L), Some (-1n), Some (-1.5s),
  Some (Bytes.of_string "a")
[%%expect.type {|
val x :
  int8 option * int16 option * int32 option * int64 option *
  nativeint option * float32 option * bytes option
|}]


(* Long strings and bytes are truncated. *)
let x = String.make 300 'a', Bytes.make 300 'b'
[%%expect.type {|
val x : string * bytes
|}]


(* Labels of tuple elements are printed, when there are some. *)
let x = (~a:1, 2)
[%%expect.type {|
val x : a:int * int
|}]


(* Values longer than the printing length are elided. *)
let x = List.init 400 Fun.id
[%%expect.type {|
val x : int list
|}]


(* Some exceptions have a message of their own. *)
let _ = raise Out_of_memory
[%%expect.output {|
Fatal error: exception Out_of_memory
[Process exit 2]
|}]
[%%expect.type {|

|}]

let _ = raise Stack_overflow
[%%expect.type {|

|}]

