(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-external/primitive_alias_types.ml, an expect test. *)

(* The type of an external can be an alias of an arrow type. Printing it
   attaches the representation attributes of the arguments and the result
   to the arrows under the alias. *)
external f : (< m : 'a > -> int as 'a) = "%identity"
[%%expect.type {|
external f : < m : 'a > -> int as 'a = "%identity"
|}]


(* CR-someday: printing this signature fails an assertion, because the
   [[@unboxed]] attribute of the result is not attached to the arrow under the
   alias. *)
(* Moved to primitive_alias_types_crash.ml: printing its signature fails an assertion, which oxpect can't record as it compiles the test as one file. *)

