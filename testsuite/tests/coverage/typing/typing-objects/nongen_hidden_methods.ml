(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/nongen_hidden_methods.ml, an expect test. *)

(* The type of a module must not have weak type variables. They are only
   looked for in the public methods of object types: here the type of self
   while its class is being typed, which also has the private method [p]. *)

class c = object (self) method private p = 1
  method q =
    let module M = struct module type S = module type of struct let x = self end end
    in () end
[%%expect.error {|
File "_", line 2, characters 57-80:
Error: The type of this module,
       sig val x : < q : '_weak2; .. > as '_weak1 end,
       contains non-generalizable type variable(s).
       (see manual section 6.1.2)
File "_", line 2, characters 68-69:
  The type of this value, < q : '_weak2; .. > as '_weak1,
  contains the non-generalizable type variable(s) '_weak1, '_weak2.
|}]

