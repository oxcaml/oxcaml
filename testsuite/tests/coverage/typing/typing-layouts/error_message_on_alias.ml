(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-layouts/error_message_on_alias.ml (expect test): the
   items of it that reach code that no other test in stage 1 reaches, converted
   to oxpect. *)

(* The [@error_message] attribute of an alias is shown in the errors on the
   annotation of its variable, and not that of the aliased type. *)
module type a = sig
  type t : float64
  val f : 'a -> t -> (t as ('a : value)[@error_message "Custom message"])
end
[%%expect.error {|
File "_", line 2, characters 33-38:
Error: Bad layout annotation:
         The layout of t is float64
           because of the definition of t at file "<phrase_0>", line 1, characters 2-18.
         But the layout of t must be a value layout
           because of the annotation on the type variable 'a.
           Custom message
|}]
