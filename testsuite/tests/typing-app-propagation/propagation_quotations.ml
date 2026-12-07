(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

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
Line 4, characters 16-20:
4 | let pair x y = (eval x, y)
                    ^^^^
Error: Unbound value "eval"
|}]
[%%expect.type {|
type t = A | B
type s = A | B
|}]

let p () : int * t = pair <[ 1 ]> A
[%%expect.error {|
Line 1, characters 21-25:
1 | let p () : int * t = pair <[ 1 ]> A
                         ^^^^
Error: Unbound value "pair"
|}]
[%%expect.type {|
|}]

let p () : int * t = pair <[ 1 ]> (A : t)
[%%expect.error {|
Line 1, characters 21-25:
1 | let p () : int * t = pair <[ 1 ]> (A : t)
                         ^^^^
Error: Unbound value "pair"
|}]
[%%expect.type {|
|}]

let p () : string * t = pair <[ 1 ]> (A : t)
[%%expect.error {|
Line 1, characters 24-28:
1 | let p () : string * t = pair <[ 1 ]> (A : t)
                            ^^^^
Error: Unbound value "pair"
|}]
[%%expect.type {|
|}]
