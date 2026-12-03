(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/open_struct_classes.ml, an expect test. *)

(* Opening a structure brings its classes and class types into scope. *)
open struct
  class c = object end
  class type ct = object end
end
[%%expect.type {|

|}]
let o : ct = new c
[%%expect.error {|
File "_", line 1, characters 8-10:
Error: Unbound type constructor ct
|}]

