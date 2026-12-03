(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/ignore_labelled.ml, an expect test. *)

(* The special typing of [%ignore] applies to unlabelled arguments of
   functions whose argument is unlabelled; otherwise the application is typed
   as usual. *)

external ign : x:int -> unit = "%ignore"
[%%expect.type {|
external ign : x:int -> unit = "%ignore"
|}]
let _ = ign 1
[%%expect.warn {|
File "_", line 1, characters 8-11:
Warning 6 [labels-omitted]: label x was omitted in the application of this
  function.
|}]
[%%expect.type {|

|}]

