(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let with_repr : (repr_ 'a). int = 1
;;
[%%expect.error {|
Line 1, characters 16-31:
1 | let with_repr : (repr_ 'a). int = 1
                    ^^^^^^^^^^^^^^^
Error: The extension "layout_poly" is disabled and cannot be used
|}]
[%%expect.type {|
|}];;
