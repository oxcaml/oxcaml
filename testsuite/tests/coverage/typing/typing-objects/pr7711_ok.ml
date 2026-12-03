(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-objects/pr7711_ok.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'a r = <w: int -> int; .. > as 'a
[%%expect.type {|
type 'a r = 'a constraint 'a = < w : int -> int; .. >
|}]
;;

class type virtual ct = object('self)
  constraint 'self = 'not_self r
end
[%%expect.type {|
class type virtual ct = object method virtual w : int -> int end
|}]
;;
