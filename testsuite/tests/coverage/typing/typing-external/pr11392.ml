(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-external/pr11392.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type 'self nat =
  | Z
  | S of 'self
[%%expect.type {|
type 'self nat = Z | S of 'self
|}]
;;

(* without rectypes: rejected *)
external cast : int -> 'self nat as 'self = "%identity"
[%%expect.error {|
File "_", line 1, characters 37-41:
Error: This alias is bound to type int -> 'a nat
       but is used as an instance of type 'a
       The type variable 'a occurs inside int -> 'a nat
|}]
;;
