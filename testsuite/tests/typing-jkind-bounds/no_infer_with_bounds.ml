(* TEST
   flags = "-no-ikinds";
   oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(****************************)
(* Test 1: unboxed products *)

let use_portable (_ : (_ : value & value) @ portable) = ()
let use_uncontended (_ : (_ : value & value) @ uncontended) = ()

[%%expect.type {|
val use_portable : ('a : value & value). 'a @ portable -> unit
val use_uncontended : ('a : value & value). 'a -> unit
|}]

let f (x : #( (int -> int) list * int ref list ) @ nonportable contended) =
  use_portable x

[%%expect.error {|
Line 2, characters 15-16:
2 |   use_portable x
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let f (x : #( (int -> int) list * int ref list ) @ nonportable contended) =
  use_uncontended x

[%%expect.error {|
Line 2, characters 18-19:
2 |   use_uncontended x
                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

let f (x : #( unit list * string list ) @ nonportable contended) =
  use_portable x;
  use_uncontended x

[%%expect.type {|
val f : #(unit list * string list) @ contended -> unit
|}]
