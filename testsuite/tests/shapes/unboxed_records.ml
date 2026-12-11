(* TEST
 flags = "-dshape";
 oxpect;
*)

type t = #{ a : int; b : string }
[%%expect.type {|
type t = #{ a : int; b : string; }
|}]
