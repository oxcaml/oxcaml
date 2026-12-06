(* TEST
 flags = "-strict-sequence";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/strict_sequence_denominations.ml, an expect test. *)

(* With [-strict-sequence], the left-hand side of a sequence is typed before
   being checked to have type [unit], so the error describes the kind of
   expression. *)

let _ = (match 1 with _ -> 1); ()
[%%expect.error {|
File "_", line 1, characters 8-29:
Error: This match expression has type int
       but an expression was expected of type unit
       because it is in the left-hand side of a sequence
|}]


let _ = (try 1 with _ -> 1); ()
[%%expect.error {|
File "_", line 1, characters 8-27:
Error: This try-with expression has type int
       but an expression was expected of type unit
       because it is in the left-hand side of a sequence
|}]

