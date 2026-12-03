(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/stack_allocated_objects.ml, an expect test. *)

(* Objects cannot be allocated on the stack. *)

class c = object method m = 1 end
[%%expect.type {|
class c : object method m : int end
|}]
let f () = let x = stack_ (new c) in ()
[%%expect.warn {|
File "_", line 1, characters 15-16:
Warning 26 [unused-var]: unused variable x.
|}]
[%%expect.error {|
File "_", line 1, characters 26-33:
Error: Stack allocating objects is not yet supported;
       they are currently always heap allocated.
|}]

