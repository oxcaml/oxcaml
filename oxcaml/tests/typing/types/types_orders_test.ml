(* The comparison functions of [Types] are total orders, so that they can order
   the nodes of ikind formulas and the elements of sets.

   Each sample has one element of each shape, and several elements of the shapes
   whose comparison looks inside them. *)

open Types
open Types_test_util

let path name = Path.Pident (Ident.create_local name)

let p = path "p"

let q = path "q"

let () =
  section "Rigid_name.compare";
  let uid1 = Shape.Uid.mk ~current_unit:None in
  let uid2 = Shape.Uid.mk ~current_unit:None in
  let provenance id =
    Rigid_name.provenance ~id ~ty:(Format_doc.Doc.msg "t") ~plural:false
  in
  check_total_order "rigid names" Rigid_name.compare
    [ "atom p 0", Rigid_name.atomic p 0;
      "atom p 1", Rigid_name.atomic p 1;
      "atom q 0", Rigid_name.atomic q 0;
      "katom p", Rigid_name.katom p;
      "katom q", Rigid_name.katom q;
      "param 1", Rigid_name.param 1;
      "param 2", Rigid_name.param 2;
      "provenance 1", provenance 1;
      "provenance 2", provenance 2;
      "unknown 1", Rigid_name.unknown uid1;
      "unknown 2", Rigid_name.unknown uid2 ]

let () =
  section "compare_tag";
  let ordinary i = Ordinary { src_index = i; runtime_tag = i } in
  let tags =
    [ "ordinary 0", ordinary 0;
      "ordinary 1", ordinary 1;
      "extension p", Extension p;
      "extension q", Extension q;
      "null", Null ]
  in
  check_total_order "tags" compare_tag tags;
  (* Tags are equal exactly when they compare equal. *)
  List.iter
    (fun (la, a) ->
      List.iter
        (fun (lb, b) ->
          if equal_tag a b <> (compare_tag a b = 0)
          then
            Printf.printf "equal_tag and compare_tag differ on %s, %s\n" la lb)
        tags)
    tags

let () =
  section "compare_mixed_block_element";
  let scannable_max = Scannable Jkind_types.Scannable_axes.max in
  let scannable_value = Scannable Jkind_types.Scannable_axes.value_axes in
  check_total_order "mixed block elements" compare_mixed_block_element
    [ "scannable max", scannable_max;
      "scannable value", scannable_value;
      "float_boxed", Float_boxed;
      "float64", Float64;
      "float32", Float32;
      "word", Word;
      "untagged_immediate", Untagged_immediate;
      "bits8", Bits8;
      "bits16", Bits16;
      "bits32", Bits32;
      "bits64", Bits64;
      "vec128", Vec128;
      "vec256", Vec256;
      "vec512", Vec512;
      "mask", Mask;
      "void", Void;
      "product [float64; bits8]", Product [| Float64; Bits8 |];
      "product [float64; bits16]", Product [| Float64; Bits16 |];
      "addressable float64", Addressable Float64;
      "addressable bits8", Addressable Bits8 ];
  (* CR-someday: [compare_mixed_block_element] is not antisymmetric on scannable
     elements whose axes are incomparable: each compares greater than the other.
     It is unused by the compiler (see types.mli). *)
  let a =
    Scannable { nullability = Non_null; separability = Maybe_separable }
  in
  let b = Scannable { nullability = Maybe_null; separability = Separable } in
  Printf.printf "incomparable axes: compare a b = %d, compare b a = %d\n"
    (compare_mixed_block_element a b)
    (compare_mixed_block_element b a)

let () =
  section "compare_type";
  let ty () = Btype.newgenty (Ttuple [None, Predef.type_int]) in
  let t1 = ty () and t2 = ty () and t3 = ty () in
  check_total_order "types" compare_type ["t1", t1; "t2", t2; "t3", t3];
  (* A type compares equal to the type it is linked to. *)
  let t4 = ty () in
  link_type t4 t1;
  Printf.printf "linked types compare equal: %b\n" (compare_type t4 t1 = 0)
