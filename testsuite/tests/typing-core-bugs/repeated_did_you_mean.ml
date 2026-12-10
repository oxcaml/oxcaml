(* TEST
 oxpect;
*)

(* MPR 7864 *)

let foo = 12
module M = struct
  let foo = 13
end
open M

let _ = fox;;
[%%expect.error {|
File "_", line 1, characters 8-11:
Error: Unbound value fox
Hint:   Did you mean foo?
|}]
[%%expect.type {|
|}]
