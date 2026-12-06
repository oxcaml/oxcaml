(* TEST
 flags = "-extension comprehensions";
 oxpect;
*)

(* From testsuite/tests/comprehensions/list_comprehensions_pure.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(******************************************************************************)
(**** Errors ****)

(* Can't iterate over non-lists *)
[x for x in 100]
[%%expect.error {|
File "_", line 1, characters 12-15:
Error: The constant 100 has type int but an expression was expected of type
         'a list
       because it is in a for-in iterator in a list comprehension
|}];;
;;

(* to/downto are only for ints *)
[x for x = 1.5 to 4.2]
[%%expect.error {|
File "_", line 1, characters 11-14:
Error: The constant 1.5 has type float but an expression was expected of type
         int
       because it is in a range-based for iterator start index in a comprehension
|}];;
;;
