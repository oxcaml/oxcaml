(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* The box operator requires no extension flags *)

type t : value box
[%%expect.type {|

type t : value box
|}]

type t : bits8 box
[%%expect.type {|
type t : bits8 box
|}]
