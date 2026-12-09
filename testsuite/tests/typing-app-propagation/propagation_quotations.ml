(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

#syntax quotations on

(* [eval] stub *)
open (struct
  let eval x = x |> Obj.magic_many |> Obj.magic
end : sig
  val eval : 'a expr @ once -> 'a eval
end)
[%%expect.type {|
|}]

type t = A | B
type s = A | B

let pair x y = (eval x, y)
[%%expect.error {|
File "_", line 1, characters 16-20:
Error: Unbound value eval
|}]
[%%expect.type {|
|}]

let p () : int * t = pair <[ 1 ]> A
[%%expect.error {|
File "_", line 1, characters 21-25:
Error: Unbound value pair
|}]
[%%expect.type {|
|}]

let p () : int * t = pair <[ 1 ]> (A : t)
[%%expect.error {|
File "_", line 1, characters 21-25:
Error: Unbound value pair
|}]
[%%expect.type {|
|}]

let p () : string * t = pair <[ 1 ]> (A : t)
[%%expect.error {|
File "_", line 1, characters 24-28:
Error: Unbound value pair
|}]
[%%expect.type {|
|}]
