(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

#syntax quotations on

(* [inject] stub *)
open (struct
  let inject x = x |> Obj.magic
end : sig
  val inject : 'a eval -> 'a expr
end)
[%%expect.type {|
val inject : 'a eval -> 'a expr
|}]

let f x = inject x
[%%expect.type {|
val f : 'a eval -> 'a expr
|}]

let f (x : int) = (x : _ eval)
[%%expect.type {|
val f : int -> int
|}]

let f x : <[int]> expr = inject 0
[%%expect.type {|
val f : 'a -> <[int]> expr
|}]

let f (n : int) = inject n;;
[%%expect.type {|
val f : int -> <[int]> expr
|}];;

let f (r : int ref) = inject r;;
[%%expect.type {|
val f : int ref -> <[int ref]> expr
|}];;

let f (k : int -> string * bool) = inject k;;
[%%expect.type {|
val f : (int -> string * bool) -> <[int -> string * bool]> expr
|}];;

let f (r : int ref) = <[ fun () -> incr $(inject r) ]>;;
[%%expect.type {|
val f : int ref -> <[unit -> unit]> expr
|}];;

let f (x : <[<[int]>]> eval eval) : int = x;;
[%%expect.error {|
Line 1, characters 42-43:
1 | let f (x : <[<[int]>]> eval eval) : int = x;;
                                              ^
Error: The value "x" has type "<[<[int]>]> eval eval"
       but an expression was expected of type "int"
       Type "$(<[<[int]>]> eval)" is not compatible with type "int"
|}];;
