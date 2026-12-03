(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/regularity_of_abbreviations.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* And in recursive modules. *)
module rec M : sig type 'a t = < m : 'a list M.t > end = M
[%%expect.error {|
File "_", line 1, characters 0-58:
Error: This recursive type is not regular.
       The type constructor M.t is defined as
         type 'a M.t
       but it is used as
         'a list M.t.
       All uses need to match the definition for the recursive type to be regular.
|}]
