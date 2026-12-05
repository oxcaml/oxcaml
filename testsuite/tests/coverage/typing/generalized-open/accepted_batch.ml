(* TEST
 oxpect;
*)

(* From testsuite/tests/generalized-open/accepted_batch.ml: the items of it
   that reach code in typing/ that no other coverage test reaches, converted
   to oxpect. *)

open (List : sig val map : ('a -> 'b) -> 'a list -> 'b list end)
