(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

let with_repr : (repr_ 'a). int = 1
;;
[%%expect.error {|
Line 3, characters 16-31:
3 | let with_repr : (repr_ 'a). int = 1
                    ^^^^^^^^^^^^^^^
Error: The extension "layout_poly" is disabled and cannot be used
|}]
[%%expect.type {|

|}];;
