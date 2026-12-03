(* TEST
 flags = "-nolabels";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/nolabels_omitted_optional.ml, an expect test. *)

(* With [-nolabels], arguments are matched to parameters in order, but an
   optional parameter whose label is not used in the application is omitted
   when an unlabelled argument remains. *)

let f ?(x = 1) y = x + y
[%%expect.type {|
val f : ?x:int -> int -> int
|}]
let _ = f 2
[%%expect.type {|

|}]


let g ?(x = 1) ~z y = x + y + z
[%%expect.type {|
val g : ?x:int -> z:int -> int -> int
|}]
let _ = g ~z:1 2
[%%expect.type {|

|}]

