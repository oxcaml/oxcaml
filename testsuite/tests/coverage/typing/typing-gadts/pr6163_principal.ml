(* TEST
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-gadts/pr6163.ml (expect test), with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

type _ nat =
    Zero : [`Zero] nat
  | Succ : 'a nat -> [`Succ of 'a] nat
[%%expect.type {|
type _ nat = Zero : [ `Zero ] nat | Succ : 'a nat -> [ `Succ of 'a ] nat
|}]
type 'a pre_nat = [`Zero | `Succ of 'a]
[%%expect.type {|
type 'a pre_nat = [ `Succ of 'a | `Zero ]
|}]
type aux =
  | Aux : [`Succ of [<[<[<[`Zero] pre_nat] pre_nat] pre_nat]] nat -> aux
[%%expect.type {|
type aux =
    Aux :
      [ `Succ of [< [< [< [ `Zero ] pre_nat ] pre_nat ] pre_nat ] ] nat -> 
      aux
|}]

let f (Aux x) =
  match x with
  | Succ Zero -> "1"
  | Succ (Succ Zero) -> "2"
  | Succ (Succ (Succ Zero)) -> "3"
  | Succ (Succ (Succ (Succ Zero))) -> "4"
  | _ -> .
[%%expect.error {|
File "_", line 6, characters 4-5:
Error: This match case could not be refuted.
       Here is an example of a value that would reach it:
       Succ (Succ (Succ (Succ (Succ Zero))))
|}]
