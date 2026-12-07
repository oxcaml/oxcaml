(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let x = ref None

class test =
object
  method b v = x := Some v
end
[%%expect.error {|
Lines 5-8, characters 0-3:
5 | class test =
6 | object
7 |   method b v = x := Some v
8 | end
Error: The type of this class,
       "class test : object method b : '_weak1 -> unit end",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
val x : '_weak1 option ref
|}]
