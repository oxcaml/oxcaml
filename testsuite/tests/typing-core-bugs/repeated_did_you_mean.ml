(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* MPR 7864 *)

let foo = 12
module M = struct
  let foo = 13
end
open M

let _ = fox;;
[%%expect.error {|
Line 11, characters 8-11:
11 | let _ = fox;;
             ^^^
Error: Unbound value "fox"
Hint:   Did you mean "foo"?
|}]
[%%expect.type {|

val foo : int
module M : sig val foo : int end

|}]
