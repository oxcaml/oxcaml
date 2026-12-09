(* Checks the order on kinds with subkinds that the meet and join of array
   element kinds rely on. *)

open Flambda2_kinds
open Flambda2_numbers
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

let class_kind ?(tagged_int = false) ?(null = false) ?(ooh_block = false)
    ?(heap_block = false) () =
  K.of_scannable_class
    (Scannable.Class.create ~may_be_tagged_int:tagged_int ~may_be_null:null
       ~may_be_ooh_block:ooh_block ~may_be_heap_block:heap_block)

let consts ints =
  K.variant
    ~consts:
      (Target_ocaml_int.Set.of_list
         (List.map
            (Target_ocaml_int.of_int Target_system.Machine_width.Sixty_four)
            ints))
    ~non_consts:Tag.Scannable.Map.empty Non_nullable

(* A variant with one non-constant constructor, of this tag and with these
   fields. *)
let block_of_fields ~tag fields =
  let tag = Option.get (Tag.Scannable.create tag) in
  K.variant ~consts:Target_ocaml_int.Set.empty
    ~non_consts:
      (Tag.Scannable.Map.singleton tag
         (K.Non_null_value_subkind.Determined (Scannable Value_only, fields)))
    Non_nullable

let block ~tag ~num_fields =
  block_of_fields ~tag (List.init num_fields (fun _ -> K.any_value))

let incomparable kind1 kind2 =
  (not (K.compatible kind1 ~when_used_at:kind2))
  && not (K.compatible kind2 ~when_used_at:kind1)

(* [K.equal] is structural, and distinguishes equal sets of integers that are
   different trees. *)
let same_values kind1 kind2 =
  K.compatible kind1 ~when_used_at:kind2
  && K.compatible kind2 ~when_used_at:kind1

let meet_is kind1 kind2 expected =
  Option.equal same_values (K.meet kind1 kind2) expected

let join_is kind1 kind2 expected =
  Option.equal same_values (K.join kind1 kind2) expected

let boxed_vec256 = K.create Boxed_vec256 Non_nullable

(* The block of a boxed vector, described as a variant with tag 0. *)
let tupled_vec128 =
  K.from_lambda_values_and_unboxed_numbers_only
    (Lambda.layout_tupled_vector Boxed_vec128)
    ~machine_width:Target_system.Machine_width.Sixty_four

(* Whether both kinds have a block shape and neither shape may be used as the
   other. [K.meet] and [K.join] are then not always the best bounds. *)
let shapes_are_incomparable kind1 kind2 =
  let shape kind =
    match (K.value_subkind kind).blocks with
    | Blocks { shape = Some shape; location = _ } ->
      Some (K.create shape Non_nullable)
    | Blocks { shape = None; location = _ } | No_blocks -> None
  in
  match shape kind1, shape kind2 with
  | Some shape1, Some shape2 -> incomparable shape1 shape2
  | None, (None | Some _) | Some _, None -> false

let bottom = class_kind ()

let null_only = class_kind ~null:true ()

let tagged_int = class_kind ~tagged_int:true ()

let tagged_int_or_null = class_kind ~tagged_int:true ~null:true ()

let tagged_int_or_ooh_block = class_kind ~tagged_int:true ~ooh_block:true ()

let tagged_int_or_heap_block = class_kind ~tagged_int:true ~heap_block:true ()

let any_block = class_kind ~ooh_block:true ~heap_block:true ()

(* An array of values of the class of the given kind. *)
let array_of kind = K.create (Value_array (K.scannable_class kind)) Non_nullable

let () =
  check "null is not a tagged integer" (incomparable null_only tagged_int);
  check "nothing is both null and a tagged integer"
    (meet_is null_only tagged_int None);
  check "a tagged integer may be used as a tagged integer or null"
    (K.compatible tagged_int ~when_used_at:tagged_int_or_null);
  check "null may be used as a tagged integer or null"
    (K.compatible null_only ~when_used_at:tagged_int_or_null);
  check "a tagged integer or null may not be used as a tagged integer"
    (not (K.compatible tagged_int_or_null ~when_used_at:tagged_int));
  check "a tagged integer or null that is not null is a tagged integer"
    (meet_is tagged_int_or_null tagged_int (Some tagged_int));
  check "the join of null and the tagged integers has both"
    (join_is null_only tagged_int (Some tagged_int_or_null))

let () =
  check "classes that overlap are incomparable"
    (incomparable tagged_int_or_ooh_block tagged_int_or_heap_block);
  check "classes that overlap meet at what they share"
    (meet_is tagged_int_or_ooh_block tagged_int_or_heap_block (Some tagged_int))

let () =
  check "sets of integers that overlap are incomparable"
    (incomparable (consts [0; 1]) (consts [1; 2]));
  check "sets of integers that overlap meet at what they share"
    (meet_is (consts [0; 1]) (consts [1; 2]) (Some (consts [1])));
  check "a set of integers may be used as a larger set"
    (K.compatible (consts [1]) ~when_used_at:(consts [0; 1]));
  check "a set of integers may not be used as a smaller set"
    (not (K.compatible (consts [0; 1]) ~when_used_at:(consts [1])));
  check "a set of integers may be used as any tagged integer"
    (K.compatible (consts [0; 1]) ~when_used_at:tagged_int);
  check "disjoint sets of integers have no integer in common"
    (meet_is (consts [0]) (consts [1]) None);
  check "the join of sets of integers is their union"
    (join_is (consts [0]) (consts [1]) (Some (consts [0; 1])))

let () =
  check "no block is two different boxed numbers"
    (meet_is K.boxed_float K.boxed_int32 None);
  check "a boxed number is a value"
    (meet_is K.boxed_float K.any_value (Some K.boxed_float));
  check "a boxed number is not an array"
    (meet_is K.boxed_float K.value_array None);
  check "a boxed vector is not a boxed number"
    (meet_is K.boxed_vec128 K.boxed_float None);
  check "boxed vectors of different sizes are different blocks"
    (meet_is K.boxed_vec128 boxed_vec256 None
    && meet_is K.boxed_vec128 K.boxed_mask None);
  check "a boxed vector may be a block of a variant with tag 0"
    (incomparable K.boxed_vec128 tupled_vec128
    && meet_is K.boxed_vec128 tupled_vec128 (Some any_block));
  check "two shapes that may be null and have no block in common share null"
    (meet_is
       (K.create Boxed_float Nullable)
       (K.create Boxed_int32 Nullable)
       (Some null_only));
  check "a field of one kind may not be used as a field of another kind"
    (incomparable
       (block_of_fields ~tag:0 [K.naked_float])
       (block_of_fields ~tag:0 [K.naked_int64]));
  check "variants with different tags have no block in common"
    (meet_is (block ~tag:0 ~num_fields:1) (block ~tag:1 ~num_fields:1) None);
  (* No block has one field and two, but [K.meet] does not compare the fields of
     two variants and so does not answer [None]. *)
  check "the meet of variants with one tag and different fields is any block"
    (incomparable (block ~tag:0 ~num_fields:1) (block ~tag:0 ~num_fields:2)
    && meet_is
         (block ~tag:0 ~num_fields:1)
         (block ~tag:0 ~num_fields:2)
         (Some any_block));
  check "float blocks of different sizes are different blocks"
    (meet_is (K.float_block ~num_fields:2) (K.float_block ~num_fields:3) None);
  check "an empty array is a float array and an array of values"
    (incomparable K.float_array K.value_array
    && meet_is K.float_array K.value_array (Some any_block));
  check "kinds of different representations have no value in common"
    (meet_is K.naked_float K.any_value None);
  check "kinds of different representations have no join"
    (join_is K.naked_float K.any_value None)

let () =
  check "an array of tagged integers may be used as an array of a larger class"
    (K.compatible (array_of tagged_int)
       ~when_used_at:(array_of tagged_int_or_null));
  check "an array of a class may not be used as an array of a smaller class"
    (not
       (K.compatible
          (array_of tagged_int_or_null)
          ~when_used_at:(array_of tagged_int)));
  check "an array of values of any class may be used as an array of any values"
    (K.compatible
       (array_of tagged_int_or_ooh_block)
       ~when_used_at:K.value_array);
  check "an array of values may be used as a generic array"
    (K.compatible (array_of tagged_int) ~when_used_at:K.generic_array);
  check "a generic array may not be used as an array of values"
    (not (K.compatible K.generic_array ~when_used_at:K.value_array));
  check "arrays of classes that overlap are incomparable"
    (incomparable
       (array_of tagged_int_or_ooh_block)
       (array_of tagged_int_or_heap_block));
  check "arrays of classes that overlap meet at an array of what they share"
    (meet_is
       (array_of tagged_int_or_ooh_block)
       (array_of tagged_int_or_heap_block)
       (Some (array_of tagged_int)));
  check "the empty array is an array of each of two classes that share no value"
    (meet_is (array_of null_only) (array_of tagged_int)
       (Some (array_of bottom)));
  check "an array of values that is a generic array is that array of values"
    (meet_is (array_of tagged_int) K.generic_array (Some (array_of tagged_int)));
  check "the join of arrays of values is an array of the join of the classes"
    (join_is (array_of null_only) (array_of tagged_int)
       (Some (array_of tagged_int_or_null)));
  check "the join of an array of values and a generic array is a generic array"
    (join_is (array_of tagged_int) K.generic_array (Some K.generic_array));
  check "an array of values is not a tagged integer"
    (meet_is (array_of tagged_int) tagged_int None)

let () =
  let kinds =
    [ bottom;
      null_only;
      tagged_int;
      tagged_int_or_null;
      tagged_int_or_ooh_block;
      tagged_int_or_heap_block;
      consts [0];
      consts [0; 1];
      consts [1; 2];
      K.boxed_float;
      K.boxed_int32;
      K.boxed_vec128;
      boxed_vec256;
      K.boxed_mask;
      tupled_vec128;
      block ~tag:0 ~num_fields:1;
      block ~tag:0 ~num_fields:2;
      block ~tag:1 ~num_fields:1;
      K.float_block ~num_fields:2;
      K.float_block ~num_fields:3;
      K.float_array;
      K.value_array;
      array_of bottom;
      array_of tagged_int;
      array_of tagged_int_or_null;
      array_of tagged_int_or_ooh_block;
      array_of tagged_int_or_heap_block;
      K.generic_array;
      K.any_non_null_value;
      K.any_value ]
    @ arrays_of_unboxed_elements
  in
  let has_values kind = not (K.equal kind bottom) in
  List.iter
    (fun kind1 ->
      check "compatible is reflexive" (K.compatible kind1 ~when_used_at:kind1);
      check "bottom may be used as any kind"
        (K.compatible bottom ~when_used_at:kind1);
      check "no value is of the bottom kind" (meet_is bottom kind1 None);
      List.iter
        (fun kind2 ->
          let meet = K.meet kind1 kind2 in
          check "meet is commutative" (meet_is kind2 kind1 meet);
          (match meet with
          | None ->
            check "kinds with no value in common are incomparable"
              ((not (has_values kind1 && has_values kind2))
              || incomparable kind1 kind2)
          | Some meet ->
            check "the meet of a kind and a larger kind is the kind"
              ((not (K.compatible kind1 ~when_used_at:kind2))
              || K.equal meet kind1);
            check "a meet is below its arguments, if shapes are comparable"
              (shapes_are_incomparable kind1 kind2
              || K.compatible meet ~when_used_at:kind1
                 && K.compatible meet ~when_used_at:kind2));
          List.iter
            (fun kind3 ->
              if
                has_values kind3
                && K.compatible kind3 ~when_used_at:kind1
                && K.compatible kind3 ~when_used_at:kind2
              then
                check "a kind below two kinds is below their meet"
                  (match meet with
                  | None -> false
                  | Some meet -> K.compatible kind3 ~when_used_at:meet))
            kinds;
          match K.join kind1 kind2 with
          | None -> check "value kinds have a join" false
          | Some join ->
            check "join is commutative" (join_is kind2 kind1 (Some join));
            check "a join is above its arguments"
              (K.compatible kind1 ~when_used_at:join
              && K.compatible kind2 ~when_used_at:join);
            check "the join of a kind and a larger kind is the larger kind"
              ((not (K.compatible kind1 ~when_used_at:kind2))
              || K.equal join kind2);
            List.iter
              (fun kind3 ->
                if
                  K.compatible kind1 ~when_used_at:kind3
                  && K.compatible kind2 ~when_used_at:kind3
                then
                  check
                    "a join is below a kind above its arguments, if shapes are \
                     comparable"
                    (shapes_are_incomparable kind1 kind2
                    || K.compatible join ~when_used_at:kind3))
              kinds)
        kinds)
    kinds
