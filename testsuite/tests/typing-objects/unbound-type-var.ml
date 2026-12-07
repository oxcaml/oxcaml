(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

class test a c =
object
  method b = c
end
[%%expect.error {|
Lines 3-6, characters 0-3:
3 | class test a c =
4 | object
5 |   method b = c
6 | end
Error: Some type variables are unbound in this type:
         class test : 'a -> 'b -> object method b : 'b end
       The method "b" has type "'b" where "'b" is unbound
|}]
[%%expect.type {|

|}]
