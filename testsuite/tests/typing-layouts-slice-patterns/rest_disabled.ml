(* TEST
   expect;
*)

(* Slice patterns with a rest are an alpha feature *)
let f = function [&| x; .. |] -> x | [&| |] -> 0
[%%expect{|
Line 1, characters 17-29:
1 | let f = function [&| x; .. |] -> x | [&| |] -> 0
                     ^^^^^^^^^^^^
Error: The extension "slice_rest" is disabled and cannot be used
|}]

let f = function [&| x; y |] -> x + y | _ -> 0
[%%expect{|
val f : int slice -> int = <fun>
|}]
