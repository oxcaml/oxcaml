(* Equality of record and variant representations up to scannable axes.

   On samples with one element of each shape (and two of the shapes that carry
   data), each equality holds between an element and a structurally equal copy
   of it, and between no two different elements. Representations that are
   variables only appear in the typedtree; comparing them is an error. *)

open Types
open Types_test_util

(* Checks that [equal a b] holds exactly when [a] and [b] are the same element
   of the sample. [copy] makes a structurally equal but physically different
   copy of an element. *)
let check_equality name equal sample ~copy =
  let ok = ref true in
  List.iteri
    (fun i (la, a) ->
      List.iteri
        (fun j (lb, b) ->
          let b = if i = j then copy b else b in
          if equal a b <> (i = j)
          then begin
            ok := false;
            Printf.printf "%s: equal %s %s is %b\n" name la lb (equal a b)
          end)
        sample)
    sample;
  if !ok then Printf.printf "%s: equal on the sample's elements only\n" name

let mixed e = [| Scannable Jkind_types.Scannable_axes.value_axes; e |]

let scannable_axes_differ =
  (* Equal up to scannable axes. *)
  [| Scannable Jkind_types.Scannable_axes.max; Float64 |]

let sort = Jkind_types.Sort.of_const Jkind_types.Sort.Const.scannable

let () =
  section "constructor representations";
  let sample =
    [ "uniform", Constructor_uniform_value;
      "mixed float64", Constructor_mixed (mixed Float64);
      "mixed bits8", Constructor_mixed (mixed Bits8);
      "immediate all void", Constructor_immediate_all_void;
      "undetermined", Constructor_undetermined ]
  in
  let copy = function
    | Constructor_mixed m -> Constructor_mixed (Array.copy m)
    | r -> r
  in
  check_equality "constructor representations"
    equal_constructor_representation_up_to_scannable_axes sample ~copy;
  Printf.printf "mixed, up to scannable axes: %b\n"
    (equal_constructor_representation_up_to_scannable_axes
       (Constructor_mixed (mixed Float64))
       (Constructor_mixed scannable_axes_differ));
  Printf.printf "variable: %s\n"
    (outcome (fun () ->
         equal_constructor_representation_up_to_scannable_axes
           (Constructor_variable [| sort, Predef.type_int |])
           Constructor_uniform_value))

let () =
  section "variant representations";
  let known shape = Cstr_layout_known { shape; sorts = [||] } in
  let sample =
    [ "unboxed", Variant_unboxed;
      "boxed known", Variant_boxed [| known Constructor_uniform_value |];
      "boxed undetermined", Variant_boxed [| Cstr_layout_undetermined |];
      ( "boxed known mixed",
        Variant_boxed [| known (Constructor_mixed (mixed Float64)) |] );
      "extensible", Variant_extensible;
      "with null", Variant_with_null ]
  in
  let copy = function
    | Variant_boxed a -> Variant_boxed (Array.copy a)
    | r -> r
  in
  check_equality "variant representations"
    equal_variant_representation_up_to_scannable_axes sample ~copy

let () =
  section "record representations";
  let ordinary = Ordinary { src_index = 0; runtime_tag = 0 } in
  let dummy a b =
    Record_dummy { represent_as_float_array = a; flatten_floats = b }
  in
  let sample =
    [ "unboxed", Record_unboxed;
      ( "inlined",
        Record_inlined (ordinary, Constructor_uniform_value, Variant_boxed [||])
      );
      ( "inlined other tag",
        Record_inlined
          ( Ordinary { src_index = 1; runtime_tag = 1 },
            Constructor_uniform_value,
            Variant_boxed [||] ) );
      "boxed", Record_boxed;
      "float", Record_float;
      "ufloat", Record_ufloat;
      "mixed float64", Record_mixed (mixed Float64);
      "mixed bits8", Record_mixed (mixed Bits8);
      "dummy float array", dummy true false;
      "dummy flatten floats", dummy false true;
      "undetermined", Record_undetermined ]
  in
  let copy = function
    | Record_mixed m -> Record_mixed (Array.copy m)
    | Record_inlined (t, c, Variant_boxed a) ->
      Record_inlined (t, c, Variant_boxed (Array.copy a))
    | r -> r
  in
  check_equality "record representations"
    equal_record_representation_up_to_scannable_axes sample ~copy;
  Printf.printf "variable: %s\n"
    (outcome (fun () ->
         equal_record_representation_up_to_scannable_axes Record_boxed
           (Record_variable [| sort, Predef.type_int |])))

let () =
  section "unboxed record representations";
  check_equality "unboxed record representations"
    equal_record_unboxed_product_representation_up_to_scannable_axes
    [ "determined", Record_unboxed_product;
      "undetermined", Record_unboxed_product_undetermined ]
    ~copy:Fun.id;
  Printf.printf "variable: %s\n"
    (outcome (fun () ->
         equal_record_unboxed_product_representation_up_to_scannable_axes
           (Record_unboxed_product_variable [| sort |]) Record_unboxed_product))

let () =
  section "mixed block elements";
  (* Products are equal element-wise, up to scannable axes. *)
  let eq = equal_mixed_block_element_up_to_scannable_axes in
  Printf.printf "equal products: %b, different products: %b\n"
    (eq (Product scannable_axes_differ) (Product (mixed Float64)))
    (eq (Product (mixed Float64)) (Product (mixed Bits8)));
  Printf.printf "equal addressable: %b, different addressable: %b\n"
    (eq (Addressable Float64) (Addressable Float64))
    (eq (Addressable Float64) (Addressable Bits8))
