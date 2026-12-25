(* TEST
 flags = "-djsir -nopervasives";
 jsir;
*)

(* Checks that the [variant_only] field of Flambda 2's [Is_int] reaches JSIR.
   Matching on a variant gives [is_int] with [variant_only], whose argument is
   a block or the immediate of a constant constructor, and [Obj.is_int] gives
   [is_int] without it, whose argument can be any value.

   The difference matters under wasm_of_ocaml, where integers that do not fit
   in an [i31] are boxed: [is_int] tests for both representations, unless it
   is [variant_only], as the immediates of a variant fit in an [i31]. *)

external is_int : 'a -> bool = "%obj_is_int"

let[@inline never] variant x = match x with None -> 0 | Some y -> y

let[@inline never] polymorphic_variant x = match x with `A -> 0 | `B y -> y

let[@inline never] generic x = is_int x
