(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

#syntax quotations on

(* Tests that we can encode eval-constraints ['a eval = 'b] using GADTs. *)

type ('a, 'b) evals = Persistent : ('a, 'a eval) evals
[%%expect.type {|
type ('a, 'b) evals = Persistent : ('a, 'a eval) evals
|}]

(* [eval] stub, with and without the witness *)
open (struct
  let eval w x = x |> Obj.magic_many |> Obj.magic
end : sig
  val eval : ('a, 'b) evals -> 'a expr @ once -> 'b
end)
let eval' x = eval Persistent x
[%%expect.error {|
Line 1, characters 14-18:
1 | let eval' x = eval Persistent x
                  ^^^^
Error: Unbound value "eval"
|}]
[%%expect.type {|
|}]

(*** Basics ***)

let f (x : <[int]> expr) = eval Persistent x
[%%expect.error {|
Line 1, characters 27-31:
1 | let f (x : <[int]> expr) = eval Persistent x
                               ^^^^
Error: Unbound value "eval"
|}]
[%%expect.type {|
|}]

let f x : int = eval Persistent x
[%%expect.error {|
Line 1, characters 16-20:
1 | let f x : int = eval Persistent x
                    ^^^^
Error: Unbound value "eval"
|}]
[%%expect.type {|
|}]

let f x = eval (Persistent : (<[int]>, _) evals) x
[%%expect.error {|
Line 1, characters 10-14:
1 | let f x = eval (Persistent : (<[int]>, _) evals) x
              ^^^^
Error: Unbound value "eval"
|}]
[%%expect.type {|
|}]

(*** Delaying persistence proofs ***)

(** A simple example that also type-checks without explicit witnesses **)

let f u v x y = if eval u x then eval v y else 0
[%%expect.error {|
Line 1, characters 19-23:
1 | let f u v x y = if eval u x then eval v y else 0
                       ^^^^
Error: Unbound value "eval"
|}]
let g () = f Persistent Persistent <[true]> <[42]>
[%%expect.error {|
Line 1, characters 11-12:
1 | let g () = f Persistent Persistent <[true]> <[42]>
               ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}]
let f' x y = if eval' x then eval' y else 0
[%%expect.error {|
Line 1, characters 16-21:
1 | let f' x y = if eval' x then eval' y else 0
                    ^^^^^
Error: Unbound value "eval'"
|}]
let g' () = f' <[true]> <[42]>
[%%expect.error {|
Line 1, characters 12-14:
1 | let g' () = f' <[true]> <[42]>
                ^^
Error: Unbound value "f'"
|}]
[%%expect.type {|
|}]

(** More complex example which needs a witness for ['a eval = 'b list] **)

let f w xs e = eval w xs |> List.map e
[%%expect.error {|
Line 1, characters 15-19:
1 | let f w xs e = eval w xs |> List.map e
                   ^^^^
Error: Unbound value "eval"
|}]
[%%expect.type {|
|}]
let g () =
  f Persistent
    <[ [0; 1; 2] ]> (fun x -> x + 1)
[%%expect.error {|
Line 2, characters 2-3:
2 |   f Persistent
      ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}]
(* A type annotation is necessary to narrow ['a] to [int list] *)
let g () =
    f (Persistent : (<[int list]>, _) evals)
      <[ [0; 1; 2] ]> (fun x -> x + 1)
[%%expect.error {|
Line 2, characters 4-5:
2 |     f (Persistent : (<[int list]>, _) evals)
        ^
Error: Unbound value "f"
|}]
[%%expect.type {|
|}]

(* Without a witness, we cannot constrain ['a eval = 'b list]:
   we would have to make ['a] non-generalizable to make it persistent *)
let f' xs e = eval' xs |> List.map e
[%%expect.error {|
Line 1, characters 14-19:
1 | let f' xs e = eval' xs |> List.map e
                  ^^^^^
Error: Unbound value "eval'"
|}]
[%%expect.type {|
|}]
