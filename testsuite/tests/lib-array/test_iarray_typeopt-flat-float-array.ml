(* TEST
   include stdlib_stable;
   flags = "-dlambda";
   flat-float-array;
   expect;
*)

module Array = Stdlib.Array
open Stdlib_stable.IarrayLabels

[%%expect {|
0
module Array = Array
0
|}]

(* Regression test showing that an [i]array of iarrays
   has element kind [addr].

   With the flat float array optimization enabled, an [: :] of
   polymorphic element type uses the generic representation [?]. *)

let _ = [: [: :] :];;

[%%expect {|
(makearray_imm[addr] (makearray_imm[?]))
- : 'a iarray iarray = [:[::]:]
|}]

let _ = [| [: :] |];;

[%%expect {|
(makearray[addr] (makearray_imm[?]))
- : '_weak1 iarray array = [|[::]|]
|}]
