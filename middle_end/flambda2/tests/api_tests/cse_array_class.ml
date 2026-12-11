open Flambda2_bound_identifiers
open Flambda2_identifiers
open Flambda2_kinds
open Flambda2_term_basics
module P = Flambda2_terms.Flambda_primitive

(* Primitives on one array that expect elements of different classes are
   eligible for CSE under one key, except those that make an array of unboxed
   products: there, the classes decide whether the GC scans the array. *)
let test () =
  let var name = Variable.create name Flambda_kind.value in
  let arr = Simple.var (var "arr") in
  let i = Simple.var (var "i") in
  let heap = Alloc_mode.For_allocations.heap ~alloc_region:(var "region") in
  let any = Lambda.any_value_class in
  let tagged_int = Lambda.tagged_int_class in
  let gc_ignorable = Lambda.gc_ignorable_or_null_class in
  let check name cls1 cls2 (prim : Scannable.Class.t -> P.primitive_application)
      =
    let key cls = P.Eligible_for_cse.create_exn (prim cls) in
    Format.eprintf "%s: %s@." name
      (if P.Eligible_for_cse.equal (key cls1) (key cls2)
       then "one key"
       else "two keys")
  in
  check "Array_load" any tagged_int (fun cls ->
      Binary (Array_load (Values cls, Values cls, Immutable), arr, i));
  check "Array_load from an array of unboxed products of values" any tagged_int
    (fun cls ->
      Binary
        ( Array_load
            (Unboxed_product [Values cls; Values cls], Values cls, Immutable),
          arr,
          i ));
  check "Array_load from an array of unboxed products with floats" gc_ignorable
    tagged_int (fun cls ->
      Binary
        ( Array_load
            (Unboxed_product [Values cls; Naked_floats], Values cls, Immutable),
          arr,
          i ));
  check "Array_load of a vector" gc_ignorable tagged_int (fun cls ->
      Binary (Array_load (Values cls, Naked_vec128s, Immutable), arr, i));
  check "Array_length" any tagged_int (fun cls ->
      Unary (Array_length (Array_kind (Values cls)), arr));
  check "Make_array" any tagged_int (fun cls ->
      Variadic (Make_array (Values cls, Immutable, heap), [arr]));
  check "Make_array of unboxed products" any tagged_int (fun cls ->
      Variadic
        ( Make_array (Unboxed_product [Values cls; Values cls], Immutable, heap),
          [arr; i] ));
  (* The key of a load is itself a load that [to_cmm] accepts. *)
  let key_array_kind (prim : P.primitive_application) k =
    match[@ocaml.warning "-fragile-match"]
      P.Eligible_for_cse.to_primitive (P.Eligible_for_cse.create_exn prim)
    with
    | Binary (Array_load (array_kind, _, _), _, _) -> k array_kind
    | _ -> Format.eprintf "The key is not a load@."
  in
  key_array_kind
    (Binary (Array_load (Values tagged_int, Naked_vec128s, Immutable), arr, i))
    (fun array_kind ->
      Format.eprintf "Key of a vector load: the GC %s the array@."
        (if P.Array_kind.must_be_gc_scannable array_kind
         then "must scan"
         else "can ignore"));
  key_array_kind
    (Binary
       ( Array_load
           ( Unboxed_product [Values tagged_int; Naked_floats],
             Values tagged_int,
             Immutable ),
         arr,
         i ))
    (fun array_kind ->
      Format.eprintf
        "Key of a load from an array of unboxed products with floats: %s@."
        (match P.Array_kind.must_be_gc_scannable array_kind with
        | true -> "the GC must scan the array"
        | false -> "the GC can ignore the array"
        | exception Misc.Fatal_error -> "not an array kind"))

let _ =
  let comp_unit =
    let linkage_name = Compilation_unit.Name.of_string "camlTest" in
    Compilation_unit.create Compilation_unit.Prefix.empty linkage_name
  in
  let unit_info = Unit_info.make_dummy ~input_name:"camlTest" comp_unit in
  Env.set_current_unit unit_info;
  test ()
