(* TEST
 oxpect;
*)

class test a c =
object
  method b = c
end

[%%expect.error {|
File "_", lines 1-3, characters 0-3:
Error: Some type variables are unbound in this type:
         class test : 'a -> 'b -> object method b : 'b end
       The method b has type 'b where 'b is unbound
|}]
[%%expect.type {|
|}]
