(* TEST
   oxpect;
*)

let with_repr : (repr_ 'a). int = 1
;;
[%%expect.error {|
File "_", line 1, characters 16-31:
Error: The extension "layout_poly" is disabled and cannot be used
|}]
[%%expect.type {|
|}];;
