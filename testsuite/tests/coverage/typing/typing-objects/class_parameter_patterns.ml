(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_parameter_patterns.ml, an expect test. *)

(* Class parameters can be any pattern. *)

class c (`A | `B) = object end
[%%expect.type {|
class c : [< `A | `B ] -> object  end
|}]


(* An unused alias in a class parameter is reported. *)
class c (_ as y) = object end
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 26 [unused-var]: unused variable y.
|}]
[%%expect.type {|
class c : 'a -> object  end
|}]

