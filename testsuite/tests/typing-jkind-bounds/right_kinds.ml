(* TEST
   flags = "-no-ikinds";
   oxpect;
*)

(* Test that "with" syntax isn't allowed in locations that expect a right-kind *)

type ('a : immutable_data with int) t
[%%expect.error {|
File "_", line 1, characters 31-34:
Error: 'with' syntax is not allowed on a right kind.
|}]
[%%expect.type {|
|}]

type 'a t = { x : ('a : value mod portable with int) }
[%%expect.error {|
File "_", line 1, characters 48-51:
Error: 'with' syntax is not allowed on a right kind.
|}]
[%%expect.type {|
|}]

val foo : ('a : value mod portable with 'a). 'a -> unit
[%%expect.error {|
File "_", line 1, characters 40-42:
Error: 'with' syntax is not allowed on a right kind.
|}]
[%%expect.type {|
|}]

let foo (type a : value mod portable with int option) (x : a) = ()
[%%expect.error {|
File "_", line 1, characters 42-52:
Error: 'with' syntax is not allowed on a right kind.
|}]
[%%expect.type {|
|}]

let foo (x : ('a : value mod portable with 'b)) (y : 'b) = ()
[%%expect.error {|
File "_", line 1, characters 43-45:
Error: 'with' syntax is not allowed on a right kind.
|}]
[%%expect.type {|
|}]
