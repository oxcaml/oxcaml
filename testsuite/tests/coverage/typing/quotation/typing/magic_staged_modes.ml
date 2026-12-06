(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/magic_staged_modes.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

(* The attribute is quoted appropriately *)
<[ fun x -> (<[ ($x [@magic_staged_modes]) ]> [@magic_staged_modes]) ]>
;;
