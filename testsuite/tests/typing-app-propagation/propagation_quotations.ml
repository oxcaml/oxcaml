(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

#syntax quotations on

(* [eval] stub *)
open (struct
  let eval x = x |> Obj.magic_many |> Obj.magic
end : sig
  val eval : 'a expr @ once -> 'a eval
end)
[%%expect.type {|
val eval : 'a expr @ once -> 'a eval
|}]

type t = A | B
type s = A | B

let pair x y = (eval x, y)
[%%expect.type {|
type t = A | B
type s = A | B
val pair : 'a expr -> 'b -> 'a eval * 'b
|}]

let p () : int * t = pair <[ 1 ]> A
[%%expect.type {|
val p : unit -> int * t
|}]

let p () : int * t = pair <[ 1 ]> (A : t)
[%%expect.type {|
val p : unit -> int * t
|}]

let p () : string * t = pair <[ 1 ]> (A : t)
[%%expect.error {|
Line 1, characters 32-33:
1 | let p () : string * t = pair <[ 1 ]> (A : t)
                                    ^
Error: The constant "1" has type "int" but an expression was expected of type
         "string"
|}]
