(* TEST
 oxpect;
*)

(* From testsuite/tests/oxpect/lambda.ml: the items of it that reach code in
   typing/ that no other coverage test reaches, converted to oxpect. *)

let add3 a b c = a + b + c
[%%expect.lambda {|
add3 =
  (function {nlocal = 0} a[value<int>] b[value<int>] c[value<int>] : int
    (%int_add (%int_add a b) c))
|}]
