(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* We can move this back to [parsing.ml] when mixed blocks
   exit alpha.
*)

type t = C of float#;;
[%%expect.type {|
type t = C of float#
|}];;

type t = C : float# -> t;;
[%%expect.type {|
type t = C : float# -> t
|}];;
