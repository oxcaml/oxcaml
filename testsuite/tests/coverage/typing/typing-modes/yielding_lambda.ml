(* TEST
   flags = "-extension include_functor";
   oxpect;
*)

(* From testsuite/tests/typing-modes/yielding_lambda.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* With mutual recursion this time *)
let (_ : int) =
  let rec f =
    let g = fun x ->
      if x <= 0
      then 0
      else begin match h with
        | `Foo f -> f (x - 1)
      end in
    g
  and h =
    `Foo (fun x -> f x)
  in
  f 5
[%%expect.type {|

|}]
