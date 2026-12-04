(* TEST
 flags = "-Oclassic -O3";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-products/record_any_field_inference.ml:
   the items of it that reach code in typing/ that no other coverage test
   reaches, converted to oxpect. *)

type ('a : any) with_id = { id : int; value : 'a }

type prod = #{ foo : int ; bar : string}

(* These functions determine the representation in slightly different ways. *)
let bar_len_1 ({ id; value = t } : prod with_id) =
  ignore (id : int);
  String.length t.#bar

(* In each of these, [x] later gets specialized to a different sort *)
let mk_prod x = { id = 1; value = x }
