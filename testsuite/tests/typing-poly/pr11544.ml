(* TEST
  oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module M = struct type t = T end
let poly3 : 'b. M.t -> 'b -> 'b =
  fun T x -> x
[%%expect.type {|
val poly3 : M.t -> 'b -> 'b
|}];;
