(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/abstract_rows.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)
type u = <x:int>
[%%expect.type {|
type u = < x : int >
|}]
type t = private <u; ..>
[%%expect.type {|
type t = private < x : int; .. >
|}]

let f (x:t) (y:u) = x = y
[%%expect.error {|
File "_", line 1, characters 24-25:
Error: The value y has type u but an expression was expected of type t
       The second object type has an abstract row, it cannot be closed
|}]



let g (x:u) (y:t) = x = y
[%%expect.error {|
File "_", line 1, characters 24-25:
Error: The value y has type t but an expression was expected of type u
       The first object type has an abstract row, it cannot be closed
|}]

