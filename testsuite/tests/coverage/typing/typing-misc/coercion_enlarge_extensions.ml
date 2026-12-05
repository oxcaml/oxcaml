(* TEST
 flags = "-extension runtime_metaprogramming -extension layouts_alpha -extension layout_poly_alpha";
 flags += " -syntax-quotations";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/coercion_enlarge_extensions.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* Inferred types may have absent tags, which enlarging drops *)
class c = object method m (x : [< `A | `B ]) = ignore (x : [ `A ]); x end
[%%expect.type {|
class c : object method m : [ `A ] -> [ `A ] end
|}]
