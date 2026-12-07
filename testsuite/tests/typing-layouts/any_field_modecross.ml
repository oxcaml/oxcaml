(* TEST
 flags = "-extension layouts_alpha -principal";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Regression test for mode-crossing on [any] in [-principal] toplevel *)

type ('a : any) t = { mutable contents : 'a }
let a = { contents = 0 }
[%%expect.type {|

type ('a : any) t = { mutable contents : 'a; }
val a : int t
|}]

let b @ portable = a
[%%expect.type {|
val b : int t
|}]

(* The [value] parameter has always worked; included here for contrast. *)
type ('a : value) t_value = { mutable contents : 'a }
let av = { contents = 0 }
let bv @ portable = av
[%%expect.type {|
type 'a t_value = { mutable contents : 'a; }
val av : int t_value
val bv : int t_value
|}]
