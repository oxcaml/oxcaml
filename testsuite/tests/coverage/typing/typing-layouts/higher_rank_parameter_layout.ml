(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-layouts/higher_rank_parameter_layout.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* The layout of a parameter of polymorphic type is that of its polymorphic
   type, here not representable. *)
let f : (('a : any). 'a) -> unit = fun x -> ()
[%%expect.error {|
File "_", line 1, characters 35-46:
Error: Function arguments and returns must be representable.
       The layout of ('a : any). 'a is any
         because of the annotation on the universal variable 'a.
       But the layout of ('a : any). 'a must be representable
         because we must know concretely how to pass a function argument.
|}]
