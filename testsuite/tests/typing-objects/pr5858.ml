(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

class type c = object end;;
[%%expect.type {|
class type c = object  end
|}]

module type S = sig class c: c end;;
[%%expect.error {|
Line 1, characters 29-30:
1 | module type S = sig class c: c end;;
                                 ^
Error: The class type "c" is not yet completely defined
|}]
[%%expect.type {|
|}]
