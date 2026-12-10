(* TEST
 oxpect;
*)

type (_, _) eq = Refl : ('a, 'a) eq;;
type empty = (int, unit) eq;;
[%%expect.type {|
type empty = (int, unit) eq
|}]
let f (x : ('a, empty Lazy.t) result) =
  match x with
  | Ok x -> x
  | Error (lazy _) -> .;;
[%%expect.error {|
File "_", line 3, characters 4-18:
Error: This match case could not be refuted.
       Here is an example of a value that would reach it: Error (lazy _)
|}]
[%%expect.type {|
|}]
let f (x : ('a, empty Lazy.t) result) =
  match x with
  | Ok x -> x
  | Error (lazy Refl) -> .;;
[%%expect.error {|
File "_", line 3, characters 16-20:
Error: This pattern matches values of type (int, int) eq
       but a pattern was expected which matches values of type
         empty = (int, unit) eq
       Type int is not compatible with type unit
|}]
[%%expect.type {|
|}]
