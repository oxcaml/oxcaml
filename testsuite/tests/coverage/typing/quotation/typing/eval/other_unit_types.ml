(* TEST
 readonly_files = "other_unit.ml";
 flags = "-extension runtime_metaprogramming -extension layout_poly_alpha";
 setup-ocamlc.byte-build-env;
 module = "other_unit.ml";
 ocamlc.byte;
 flags += " -I ocamlc.byte";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/eval/other_unit_types.ml, an expect test. *)


#syntax quotations on

(* Values of another compilation unit can be used inside quotations, and
   give quoted types that can't be written there: class types and
   layout-polymorphic types. [eval] reduces through them as through other
   types. We only type-check: [module type of] doesn't compile its
   argument. *)

let eval (x : 'a expr) : 'a eval = assert false
[%%expect.type {|
val eval : 'a expr -> 'a eval
|}]


(* [<[(#c as 'a) -> 'a]> eval] distributes over the arrow, but the object
   type [#c] is open, so its eval doesn't reduce further. *)
let _ = (eval <[ Other_unit.id_c ]> : int)
[%%expect.error {|
File "_", line 1, characters 17-32:
Error: The value Other_unit.id_c has type (#Other_unit.c as 'a) -> 'a
       but an expression was expected of type int
|}]


(* [<[(repr_ 'a). t]> eval] reduces to [(repr_ 'a). <[t]> eval]. *)
module type T = module type of struct
  let f () : ((repr_ 'a). 'a eval -> unit) -> unit =
    eval <[ Other_unit.apply_to_unit ]>
end
[%%expect.type {|
module type T =
  sig val f : unit -> ((repr_ 'a). 'a eval -> unit) -> unit @@ stateless end
|}]


(* CR-someday: the inferred type should print as
   [(repr_ 'a). 'a eval -> unit], as the annotated one above does. *)
module type T = module type of struct
  let f () = eval <[ Other_unit.apply_to_unit ]>
end
[%%expect.type {|
module type T =
  sig val f : unit -> (('a : a). 'a eval -> unit) -> unit @@ stateless end
|}]

