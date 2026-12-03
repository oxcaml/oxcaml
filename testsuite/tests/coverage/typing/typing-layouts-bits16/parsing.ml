(* TEST
 flags = "-extension layouts_beta";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-bits16/parsing.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t = C of int16#
[%%expect.type {|
type t = C of int16#
|}]
;;

(* Syntax: int16#c
   Interpreted as type application of [c] to [int16#].
*)
class ['a] c = object(self)
  method x :'a = assert false
end
[%%expect.type {|
class ['a] c : object method x : 'a end
|}]
;;

(* Syntax: int16 #c
   Interpreted as type application of [#c] to [int16].

   Note that [int16 #c] implicitly binds a type variable,
   so we need to name it with [as] to get some examples to
   typecheck.
*)
type t = int16 #c
[%%expect.error {|
File "_", line 1, characters 0-17:
Error: A type variable is unbound in this type declaration.
       In type int16 #c as 'a the variable 'a is unbound
|}]
;;

type t = C of int16 #c
[%%expect.error {|
File "_", line 1, characters 0-22:
Error: A type variable is unbound in this type declaration.
       In case C of (int16 #c as 'a) the variable 'a is unbound
|}]
;;
