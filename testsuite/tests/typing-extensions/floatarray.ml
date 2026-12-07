(* TEST
   oxpect;
*)
[@@@oxpect.stop_after "typing"]

let x = [|1.;2.|]
;;
[%%expect.type {|
val x : float array
|}]

let x : floatarray = [|1.; 2.|]
;;
[%%expect.type {|
val x : floatarray
|}]

let x = ([|1.; 2.|] : floatarray)
;;
[%%expect.type {|
val x : floatarray
|}]

let f (a : floatarray) = match a with [|x|] -> x | _ -> assert false
;;
[%%expect.type {|
val f : floatarray -> float
|}]

let _ = f [|1.|]
;;
[%%expect.type {|
- : float
|}]

(* Does not work without the annotation *)

let f a = match a with [|_|] -> Float.Array.length a | _ -> assert false
;;
[%%expect.error {|
Line 1, characters 51-52:
1 | let f a = match a with [|_|] -> Float.Array.length a | _ -> assert false
                                                       ^
Error: The value "a" has type "'a array" but an expression was expected of type
         "Float.Array.t" = "floatarray"
|}]

type s = floatarray
type t = s
let x : t = [||]
;;
[%%expect.type {|
type s = floatarray
type t = s
val x : t
|}]

let f a =
  let _ = Float.Array.length a in
  match a with
  | [||] -> ()
  | _ -> ()
;;
[%%expect.principal {|
Line 4, characters 4-8:
4 |   | [||] -> ()
        ^^^^
Warning 18 [not-principal]: this type-based array disambiguation is not
  principal.

val f : Float.Array.t -> unit
|}]
[%%expect.type {|
val f : Float.Array.t -> unit
|}]
