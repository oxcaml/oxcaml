(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let x = ref None
[%%expect.error {|
Line 1, characters 4-5:
1 | let x = ref None
        ^
Error: The type of this expression, "'_weak1 option ref",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]

class test =
object
  method b v = x := Some v
end

[%%expect.error {|
Lines 1-4, characters 0-3:
1 | class test =
2 | object
3 |   method b v = x := Some v
4 | end
Error: The type of this class,
       "class test : object method b : '_weak1 -> unit end",
       contains the non-generalizable type variable(s): "'_weak1".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]
