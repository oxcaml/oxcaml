(* TEST
 flags = "-extension runtime_metaprogramming -extension proofs";
 expect;
*)

#syntax quotations on

let quoted = <[ assume_safe_ 42 ]>
[%%expect {|
val quoted : <[int]> expr = <[assume_safe_ 42]>
|}]

let quoted = <[ proven_safe_ 42 ]>
[%%expect {|
val quoted : <[int]> expr = <[proven_safe_ 42]>
|}]
