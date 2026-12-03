(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-objects/class_declaration_errors.ml, with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

(* Only virtual classes have virtual fields. *)
class c = object val virtual x : int end
[%%expect.error {|
File "_", line 1, characters 10-40:
Error: This non-virtual class has virtual variables.
       The following variables are virtual : x
|}]

(* The types of classes are generalizable. *)
class c = let r = ref [] and s = ref [] in object method m = r method n = s end
[%%expect.error {|
File "_", line 1, characters 0-79:
Error: The type of this class,
       class c :
         object method m : '_weak1 list ref method n : '_weak2 list ref end,
       contains the non-generalizable type variable(s): '_weak1, '_weak2.
       (see manual section 6.1.2)
|}]
