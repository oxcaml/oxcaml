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
Line 1, characters 8-11:
1 | let _ = fox;;
            ^^^
Error: Unbound value "fox"
Hint:   Did you mean "foo"?
|}]
[%%expect.type {|
|}]
