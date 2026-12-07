(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

module A = struct
    type nil = Cstr
  end
open A
;;

type _ s =
  | Nil : nil s
  | Cons : 't s -> ('h -> 't) s
[%%expect.error {|
Line 2, characters 10-13:
2 |   | Nil : nil s
              ^^^
Error: Unbound type constructor "nil"
|}]

type ('stack, 'typ) var =
  | Head : (('typ -> _) s, 'typ) var
  | Tail : ('tail s, 'typ) var -> ((_ -> 'tail) s, 'typ) var
[%%expect.error {|
Line 2, characters 24-25:
2 |   | Head : (('typ -> _) s, 'typ) var
                            ^
Error: Unbound type constructor "s"
|}]

type _ lst =
  | CNil : nil lst
  | CCons : 'h * ('t lst) -> ('h -> 't) lst
[%%expect.error {|
Line 2, characters 11-14:
2 |   | CNil : nil lst
               ^^^
Error: Unbound type constructor "nil"
|}]
;;

let rec get_var : type stk ret. (stk s, ret) var -> stk lst -> ret = fun n s ->
  match n, s with
  | Head, CCons (h, _) -> h
  | Tail n', CCons (_, t) -> get_var n' t
;;

[%%expect.error {|
Line 1, characters 45-48:
1 | let rec get_var : type stk ret. (stk s, ret) var -> stk lst -> ret = fun n s ->
                                                 ^^^
Error: Unbound type constructor "var"
|}]
[%%expect.type {|
|}];;
