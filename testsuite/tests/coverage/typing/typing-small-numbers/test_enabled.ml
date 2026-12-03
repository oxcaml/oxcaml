(* TEST
 flags = "-extension small_numbers";
 oxpect;
*)

(* From testsuite/tests/typing-small-numbers/test_enabled.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let _ : int8 = 128s
[%%expect.error {|
File "_", line 1, characters 15-19:
Error: Integer literal exceeds the range of representable integers of type int8
|}]

(* Partial match *)
let _ : int =
  match 1s with
  | 0s -> 0
  | 1s -> 1
[%%expect.warn {|
File "_", lines 1-3, characters 2-11:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 2s
|}]
[%%expect.type {|

|}]
;;

let _ : int16 = 32768S
[%%expect.error {|
File "_", line 1, characters 16-22:
Error: Integer literal exceeds the range of representable integers of type int16
|}]

(* Partial match *)
let _ : int =
  match 1S with
  | 0S -> 0
  | 1S -> 1
[%%expect.warn {|
File "_", lines 1-3, characters 2-11:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 2S
|}]
[%%expect.type {|

|}]
;;

let _ : int =
  match #'z' with
  | #'a'..#'z' -> 0
  | #'A' -> 1
  | _ -> 2
[%%expect.type {|

|}]
;;
