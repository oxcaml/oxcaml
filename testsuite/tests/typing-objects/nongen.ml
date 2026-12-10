(* TEST
 oxpect;
*)

let x = ref None
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression, '_weak1 option ref,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]

class test =
object
  method b v = x := Some v
end

[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: The type of this class,
       class test : object method b : '_weak1 -> unit end,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]
