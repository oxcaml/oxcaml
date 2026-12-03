(* TEST
 flags += " -principal";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-poly/variant_row_unification.ml, with -principal, as
   the expect tool also runs it: the items of it that reach code that no other
   test in stage 1 reaches, converted to oxpect. *)

(* A row made absent in two types that are unified. *)
let f : ([< `A | `B ] as 'a) -> ([< `A ] as 'a) -> unit = fun _ _ -> ()
[%%expect.type {|
val f : ([< `A ] as 'a) -> 'a -> unit
|}]
