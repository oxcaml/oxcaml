(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* MPR 7864 *)

let foo = 12
module M = struct
  let foo = 13
end
open M

let _ = fox;;
[%%expect.error {|
Line 7, characters 8-11:
7 | let _ = fox;;
            ^^^
Error: Unbound value "fox"
Hint:   Did you mean "foo"?
|}]
[%%expect.type {|
val foo : int
module M : sig val foo : int end
|}]
