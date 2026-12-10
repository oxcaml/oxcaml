(* TEST
 oxpect;
*)

class type c = object end;;
[%%expect.type {|
class type c = object  end
|}]

module type S = sig class c: c end;;
[%%expect.error {|
File "_", line 1, characters 29-30:
Error: The class type c is not yet completely defined
|}]
[%%expect.type {|
|}]
