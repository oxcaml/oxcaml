(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/pr7397.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type +'a t
[%%expect.type {|
type +'a t
|}]

class type a = object
 method b : b
end

and b = object
 method a : a
end
[%%expect.type {|
class type a = object method b : b end
and b = object method a : a end
|}]

type _ response =
 | C : #a t response
[%%expect.type {|
type _ response = C : #a t response
|}]


