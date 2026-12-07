(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

[@@@ ocaml.warning "+4"]
module rec X : sig
  type t = int * bool
end = struct
  type t = A | B
  let f = function A | B -> 0
end;;
[%%expect.error {|
Lines 6-9, characters 6-3:
6 | ......struct
7 |   type t = A | B
8 |   let f = function A | B -> 0
9 | end..
Error: Signature mismatch:
       Modules do not match:
         sig type t = X.t = A | B val f : t -> int end
       is not included in
         sig type t = int * bool end
       Type declarations do not match:
         type t = X.t = A | B
       is not included in
         type t = int * bool
       The type "X.t" is not equal to the type "int * bool"
|}]
[%%expect.type {|


|}];;
