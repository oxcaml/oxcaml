(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/undeclared_methods_of_shared_self.ml, an expect test. *)

(* An immediate object whose self type is that of the enclosing class must
   declare all of its methods, including the private ones. *)

class c = object (self : 'a)
  method private p = 1
  method q = object (_ : 'a) end
end
[%%expect.error {|
File "_", line 2, characters 13-32:
Error: This object has undeclared virtual methods.
       The following methods were not declared : q p
|}]

