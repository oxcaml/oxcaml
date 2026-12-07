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

type ('stack, 'typ) var =
  | Head : (('typ -> _) s, 'typ) var
  | Tail : ('tail s, 'typ) var -> ((_ -> 'tail) s, 'typ) var

type _ lst =
  | CNil : nil lst
  | CCons : 'h * ('t lst) -> ('h -> 't) lst
;;

let rec get_var : type stk ret. (stk s, ret) var -> stk lst -> ret = fun n s ->
  match n, s with
  | Head, CCons (h, _) -> h
  | Tail n', CCons (_, t) -> get_var n' t
;;

[%%expect.error {|
Line 8, characters 10-13:
8 |   | Nil : nil s
              ^^^
Error: Unbound type constructor "nil"

Line 12, characters 24-25:
12 |   | Head : (('typ -> _) s, 'typ) var
                             ^
Error: Unbound type constructor "s"

Line 16, characters 11-14:
16 |   | CNil : nil lst
                ^^^
Error: Unbound type constructor "nil"

Line 20, characters 45-48:
20 | let rec get_var : type stk ret. (stk s, ret) var -> stk lst -> ret = fun n s ->
                                                  ^^^
Error: Unbound type constructor "var"
|}]
[%%expect.type {|
module A : sig type nil = Cstr end
|}];;
