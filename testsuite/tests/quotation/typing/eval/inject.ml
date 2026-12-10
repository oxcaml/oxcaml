(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

#syntax quotations on

(* [inject] stub *)
open (struct
  let inject x = x |> Obj.magic
end : sig
  val inject : 'a eval -> 'a expr
end)
[%%expect.type {|
|}]

let f x = inject x
[%%expect.error {|
File "_", line 1, characters 10-16:
Error: Unbound value inject
|}]
[%%expect.type {|
|}]

let f (x : int) = (x : _ eval)
[%%expect.type {|
val f : int -> int
|}]

let f x : <[int]> expr = inject 0
[%%expect.error {|
File "_", line 1, characters 25-31:
Error: Unbound value inject
|}]
[%%expect.type {|
|}]

let f (n : int) = inject n;;
[%%expect.error {|
File "_", line 1, characters 18-24:
Error: Unbound value inject
|}]
[%%expect.type {|
|}];;

let f (r : int ref) = inject r;;
[%%expect.error {|
File "_", line 1, characters 22-28:
Error: Unbound value inject
|}]
[%%expect.type {|
|}];;

let f (k : int -> string * bool) = inject k;;
[%%expect.error {|
File "_", line 1, characters 35-41:
Error: Unbound value inject
|}]
[%%expect.type {|
|}];;

let f (r : int ref) = <[ fun () -> incr $(inject r) ]>;;
[%%expect.error {|
File "_", line 1, characters 42-48:
Error: Unbound value inject
|}]
[%%expect.type {|
|}];;

let f (x : <[<[int]>]> eval eval) : int = x;;
[%%expect.error {|
File "_", line 1, characters 42-43:
Error: The value x has type <[<[int]>]> eval eval
       but an expression was expected of type int
       Type $(<[<[int]>]> eval) is not compatible with type int
|}]
[%%expect.type {|
|}];;
