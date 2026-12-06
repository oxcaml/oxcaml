(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/undefined_method_hints.ml, an expect test. *)

(* Calling an undefined method suggests a defined method with a close
   name: a public method of the object, or a method of [self] or of an
   ancestor. *)

let f (o : < m : int; mx2 : int >) = o#mx
[%%expect.error {|
File "_", line 1, characters 37-38:
Error: This expression has type < m : int; mx2 : int >
       It has no method mx
|}]


class c2 = object (self) method mmmm = 1 method p = self#mmmn end
[%%expect.error {|
File "_", line 1, characters 52-56:
Error: This expression has no method mmmn
Hint:                   Did you mean mmmm?
|}]


class c = object method mmm = 1 end
[%%expect.type {|
class c : object method mmm : int end
|}]
class d = object inherit c as super method n = super#mmn end
[%%expect.error {|
File "_", line 1, characters 47-52:
Error: This expression has no method mmn
Hint:                   Did you mean mmm?
|}]


(* Private methods are not suggested. *)
let o = object (self) method private p = 1 method m = let s = self in s#q end
[%%expect.error {|
File "_", line 1, characters 70-71:
Error: This expression has type < m : 'a >
       It has no method q
|}]


let _ = (object method foobar = 1 end)#fooba
[%%expect.error {|
File "_", line 1, characters 8-38:
Error: This expression has type < foobar : int >
       It has no method fooba
Hint:      Did you mean foobar?
|}]

