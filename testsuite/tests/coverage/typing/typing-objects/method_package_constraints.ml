(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/method_package_constraints.ml, an expect test. *)

(* Generalizing the method types of a class copies package constraints. *)

module type S = sig type t end
[%%expect.type {|
module type S = sig type t end
|}]
class c = object
  method m : (module S with type t = int) = (module struct type t = int end)
end
[%%expect.type {|
class c : object method m : (module S with type t = int) end
|}]

