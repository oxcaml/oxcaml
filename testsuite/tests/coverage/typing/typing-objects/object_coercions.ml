(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/object_coercions.ml, an expect test. *)

(* Coercions of objects: coercing [self] to the class type being defined,
   and a coercion without source type that fails because the target type
   is recursive, so the source type is not fully known. *)

class c = object (self) method m = (self :> c) end
[%%expect.type {|
class c : object method m : c end
|}]


class type d = object method m : d end
[%%expect.type {|
class type d = object method m : d end
|}]
let f (x : < m : int; .. >) = (x :> d)
[%%expect.error {|
File "_", line 1, characters 31-32:
Error: This expression cannot be coerced to type d = < m : d >; it has type
         < m : int; .. >
       but is here used with type < m : #d; .. >
       Type int is not compatible with type #d as 'a = < m : d; .. >
       The method m has type int, but the expected method type was #d
This simple coercion was not fully general
Hint: Consider using a fully explicit coercion
of the form: (foo : ty1 :> ty2)
|}]

