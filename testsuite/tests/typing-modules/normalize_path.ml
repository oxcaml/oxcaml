(* TEST
 oxpect;
*)

module X = struct

  module B = List

  exception B of {x:int}
end

let _ = X.B {x=2}
;;
[%%expect.type {|
- : exn
|}]
