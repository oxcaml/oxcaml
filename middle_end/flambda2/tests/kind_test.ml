(* Checks the order on kinds with subkinds that the meet and join of array
   element kinds rely on. *)

open Flambda2_kinds
module K = Flambda_kind.With_subkind

let check property holds = if not holds then failwith property

(* The kind that a variable of this kind of array has. *)
let kind_of_array (array_kind : Lambda.array_kind) =
  K.from_lambda_values_and_unboxed_numbers_only
    (Lambda.layout_array array_kind)
    ~machine_width:Sixty_four

let arrays_of_unboxed_elements =
  [ kind_of_array (Punboxedfloatarray Unboxed_float32);
    kind_of_array (Punboxedoruntaggedintarray Untagged_int);
    kind_of_array (Punboxedoruntaggedintarray Untagged_int8);
    kind_of_array (Punboxedoruntaggedintarray Untagged_int16);
    kind_of_array (Punboxedoruntaggedintarray Unboxed_int32);
    kind_of_array (Punboxedoruntaggedintarray Unboxed_int64);
    kind_of_array (Punboxedoruntaggedintarray Unboxed_nativeint);
    kind_of_array (Punboxedvectorarray Unboxed_vec128);
    kind_of_array (Punboxedvectorarray Unboxed_vec256);
    kind_of_array (Punboxedvectorarray Unboxed_vec512);
    kind_of_array Punboxedmaskarray;
    K.unboxed_product_array ]

let () =
  check "arrays of different unboxed elements have different kinds"
    (List.length (List.sort_uniq K.compare arrays_of_unboxed_elements)
    = List.length arrays_of_unboxed_elements);
  List.iter
    (fun kind ->
      check "an array of unboxed elements may be used as itself"
        (K.compatible kind ~when_used_at:kind);
      check "an array of unboxed elements may be used as a value"
        (K.compatible kind ~when_used_at:K.any_value);
      check "a value may not be used as an array of unboxed elements"
        (not (K.compatible K.any_value ~when_used_at:kind)))
    arrays_of_unboxed_elements
