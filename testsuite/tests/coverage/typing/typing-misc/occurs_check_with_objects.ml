(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/occurs_check_with_objects.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* An occurs check error says which type the variable occurs in. An open
   object type that occurs several times in it is printed once, and named. *)
let f (o : (< m : int; .. > as 'o)) (w : 'w) = (w : ('o * 'o * 'w) list)
[%%expect.error {|
File "_", line 1, characters 48-49:
Error: The value w has type 'w but an expression was expected of type
         ((< m : int; .. > as 'o) * 'o * 'w) list
       The type variable 'w occurs inside ('o * 'o * 'w) list
|}]
