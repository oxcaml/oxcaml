(* TEST
    flags = "-no-ikinds";
    oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/composite.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(***********************************************************************)
type t : immutable_data = int list list list list list list list list list list list list list list list list list list list list list list list list
[%%expect.error {|
File "_", line 1, characters 0-149:
Error: The kind of type int list list list list list list list list list list
                        list list list list list list list list list list
                        list list list list is 
           immutable_data
             with int list list list list list list list list list list list list list list
                  list list list list list list list list list
         because it's a boxed variant type.
       But the kind of type int list list list list list list list list list
                            list list list list list list list list list list
                            list list list list list must be a subkind of 
           immutable_data
         because of the definition of t at file "<phrase_0>", line 1, characters 0-149.
       Note: I gave up trying to find the simplest kind for the first,
       as it is very large or deeply recursive.
|}]
