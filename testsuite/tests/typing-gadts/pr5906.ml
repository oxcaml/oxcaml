(* TEST
 oxpect;
*)

type _ constant =
  | Int: int -> int constant
  | Bool: bool -> bool constant

type (_, _, _) binop =
  | Eq: ('a, 'a, bool) binop
  | Leq: ('a, 'a, bool) binop
  | Add: (int, int, int) binop

let eval (type a) (type b) (type c) (bop:(a,b,c) binop) (x:a constant)
         (y:b constant) : c constant =
  match bop, x, y with
  | Eq, Bool x, Bool y -> Bool (if x then y else not y)
  | Leq, Int x, Int y -> Bool (x <= y)
  | Leq, Bool x, Bool y -> Bool (x <= y)
  | Add, Int x, Int y -> Int (x + y)
[%%expect.warn {|
Lines 3-7, characters 2-36:
3 | ..match bop, x, y with
4 |   | Eq, Bool x, Bool y -> Bool (if x then y else not y)
5 |   | Leq, Int x, Int y -> Bool (x <= y)
6 |   | Leq, Bool x, Bool y -> Bool (x <= y)
7 |   | Add, Int x, Int y -> Int (x + y)
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(Eq, Int _, _)"
|}]

let _ = eval Eq (Int 2) (Int 3)

[%%expect.output {|
Fatal error: exception Match_failure("", 3, 2)
[Process exit 2]
|}]
[%%expect.type {|
- : bool constant
|}];;
