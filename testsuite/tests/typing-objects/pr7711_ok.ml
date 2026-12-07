(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type 'a r = <w: int -> int; .. > as 'a;;
[%%expect.type {|

type 'a r = 'a constraint 'a = < w : int -> int; .. >
|}];;

class type virtual ct = object('self)
  constraint 'self = 'not_self r
end;;
[%%expect.type {|
class type virtual ct = object method virtual w : int -> int end
|}];;
