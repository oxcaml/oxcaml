(* TEST
 flags = "-dshape";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type t = #{ a : int; b : string }
[%%expect.type {|

type t = #{ a : int; b : string; }
|}]
