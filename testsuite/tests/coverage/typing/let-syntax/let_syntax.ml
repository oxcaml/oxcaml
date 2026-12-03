(* TEST
 oxpect;
*)

(* From testsuite/tests/let-syntax/let_syntax.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let id x = x
[%%expect.type {|
val id : 'a -> 'a
|}]

let apply x f = f x
[%%expect.type {|
val apply : 'a -> ('a -> 'b) -> 'b
|}]

let pair x y = x, y
[%%expect.type {|
val pair : 'a -> 'b -> 'a * 'b
|}]

module Id = struct

  let (let+) = apply

  let (and+) = pair

end
[%%expect.type {|
module Id :
  sig
    val ( let+ ) : 'a -> ('a -> 'b) -> 'b
    val ( and+ ) : 'a -> 'b -> 'a * 'b
  end
|}]
;;

module Ill_typed_2 = struct

  let (let+) = apply
  let (and+) = fun x y -> x +. y, x -. y

end
[%%expect.type {|
module Ill_typed_2 :
  sig
    val ( let+ ) : 'a -> ('a -> 'b) -> 'b
    val ( and+ ) : float -> float -> float * float
  end
|}]
;;

let ill_typed_2 =
  Ill_typed_2.(
    let+ x = 1
    and+ y = 2 in
    x + y
  )
[%%expect.error {|
File "_", line 2, characters 13-14:
Error: The constant 1 has type int but an expression was expected of type
         float
Hint: Did you mean 1.?
|}]
;;

module Ill_typed_4 = struct

  let (let+) = apply
  let (and+) = not

end
[%%expect.type {|
module Ill_typed_4 :
  sig val ( let+ ) : 'a -> ('a -> 'b) -> 'b val ( and+ ) : bool -> bool end
|}]
;;

let ill_typed_4 =
  Ill_typed_4.(
    let+ x = 1
    and+ y = 2 in
    x + y
  )
[%%expect.error {|
File "_", line 3, characters 4-8:
Error: The operator and+ has type bool -> bool
       but it was expected to have type bool -> 'a -> 'b
       Type bool is not compatible with type 'a -> 'b
|}]
;;

module Ill_typed_5 = struct

  let (let+) = (fun x f -> not x)
  let (and+) = pair

end
[%%expect.type {|
module Ill_typed_5 :
  sig
    val ( let+ ) : bool -> 'a -> bool
    val ( and+ ) : 'a -> 'b -> 'a * 'b
  end
|}]
;;

let ill_typed_5 =
  Ill_typed_5.(
    let+ x = 1
    and+ y = 2
    and+ z = 3 in
    x + y + z
  )
[%%expect.error {|
File "_", lines 2-4, characters 9-14:
Error: These bindings have type (int * int) * int
       but bindings were expected of type bool
|}]
;;

