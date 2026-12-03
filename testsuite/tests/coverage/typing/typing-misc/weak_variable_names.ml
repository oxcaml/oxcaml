(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/weak_variable_names.ml, an expect test. *)

(* Weak type variables are named ['_weakN], with [N] counting up; a name
   already taken by a type variable in the same type is skipped. *)
let r = ref None
[%%expect.error {|
File "_", line 1, characters 4-5:
Error: The type of this expression, '_weak1 option ref,
       contains the non-generalizable type variable(s): '_weak1.
       (see manual section 6.1.2)
|}]


let p = (fun (x : 'weak2) -> x), ref None

