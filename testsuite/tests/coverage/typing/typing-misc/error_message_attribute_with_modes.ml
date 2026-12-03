(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/error_message_attribute_with_modes.ml, an expect test. *)

(* The [@error_message] attribute on a type constraint adds its message to
   type errors in the constrained expression, also when the constraint has
   modes. *)

let _ = (1 : string) [@error_message "custom"]
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The constant 1 has type int but an expression was expected of type
         string
       custom
|}]


let _ = (1 : string @ global) [@error_message "custom"]
[%%expect.error {|
File "_", line 1, characters 9-10:
Error: The constant 1 has type int but an expression was expected of type
         string
       custom
|}]

