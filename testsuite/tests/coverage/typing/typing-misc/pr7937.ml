(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/pr7937.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a r = [< `X of int & 'a ] as 'a
[%%expect.type {|
type 'a r = 'a constraint 'a = [< `X of int & 'a ]
|}]

let f: 'a. 'a r -> 'a r = fun x -> true
[%%expect.error {|
File "_", line 1, characters 35-39:
Error: The constructor true has type bool
       but an expression was expected of type ([< `X of int & 'a ] as 'a) r
|}]


