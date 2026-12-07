(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module X = struct

  module B = List

  exception B of {x:int}
end

let _ = X.B {x=2}
;;
[%%expect.type {|
module X : sig module B = List exception B of { x : int; } end
- : exn
|}]
