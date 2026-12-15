(* Checks the order on kinds with subkinds that the meet and join of array
   element kinds rely on. *)

open Flambda2_kinds
open Flambda2_numbers
module K = Flambda_kind.With_subkind
module T = Flambda2_types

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

(* [of_scannable_class] on each of the 16 classes: the GC must scan the kind if
   the class has a block that the GC manages, and the kind has null if and only
   if the class has null. *)

let () =
  List.iter
    (fun cls ->
      let kind = K.of_scannable_class cls in
      let has_managed_block = Scannable.Class.may_be_heap_block cls in
      let has_null =
        match K.nullable kind with Nullable -> true | Non_nullable -> false
      in
      check "the GC scans a kind whose class has a block that the GC manages"
        (K.must_be_gc_scannable kind || not has_managed_block);
      check "a kind has null if and only if its class has null"
        (Bool.equal has_null (Scannable.Class.may_be_null cls)))
    Scannable.Class.all

(* The subkind of each kind that is built from a class, from the shape of a
   block or from the constructors of a variant, and the answers of [compatible]
   on these kinds. *)

let ints ints =
  Target_ocaml_int.Set.of_list
    (List.map
       (Target_ocaml_int.of_int Target_system.Machine_width.Sixty_four)
       ints)

let no_ints = ints []

let tags (tags : (int * K.Non_null_value_subkind.constructor_shape) list) =
  Tag.Scannable.Map.of_list
    (List.map (fun (tag, shape) -> Tag.Scannable.create_exn tag, shape) tags)

let no_tags = tags []

let fields kinds : K.Non_null_value_subkind.constructor_shape =
  Determined (Scannable Value_only, kinds)

let class_only ~ooh_block ~heap_block (nullable : K.Nullable.t) =
  K.of_scannable_class
    (Scannable.Class.create ~may_be_tagged_int:true
       ~may_be_null:
         (match nullable with Nullable -> true | Non_nullable -> false)
       ~may_be_ooh_block:ooh_block ~may_be_heap_block:heap_block)

let value = class_only ~ooh_block:true ~heap_block:true

let gc_ignorable_value = class_only ~ooh_block:true ~heap_block:false

let no_blocks = class_only ~ooh_block:false ~heap_block:false

let tagged_integer = no_blocks Non_nullable

let tagged_integer_or_null = no_blocks Nullable

(* The subkind of each kind. *)

let () =
  let consts = ints [0; 1] in
  let non_consts = tags [0, Undetermined; 1, fields [tagged_integer]] in
  List.iter
    (fun (nullable : K.Nullable.t) ->
      let null =
        match nullable with Nullable -> true | Non_nullable -> false
      in
      let subkind_is name kind (tagged_ints : _ Scannable.tagged_ints)
          (blocks : _ Scannable.blocks) =
        let expected : K.Value_subkind.t = { null; tagged_ints; blocks } in
        check name
          (Flambda_kind.equal (K.kind kind) Flambda_kind.value
          && K.value_subkind kind = expected
          && K.nullable kind = nullable
          && Bool.equal
               (K.must_be_gc_scannable kind)
               (Scannable.Class.may_be_heap_block (Scannable.to_class expected))
          && Scannable.Class.equal (K.scannable_class kind)
               (Scannable.to_class expected))
      in
      let block (shape : K.Non_null_value_subkind.t) : _ Scannable.blocks =
        Blocks { location = Ooh_or_heap; shape = Some shape }
      in
      subkind_is "any value has any tagged integer and any block"
        (value nullable) Any_tagged_int
        (Blocks { location = Ooh_or_heap; shape = None });
      subkind_is
        "a value that the GC can ignore has any tagged integer and blocks that \
         the GC does not manage"
        (gc_ignorable_value nullable)
        Any_tagged_int
        (Blocks { location = Ooh; shape = None });
      subkind_is "a value with no blocks has any tagged integer"
        (no_blocks nullable) Any_tagged_int No_blocks;
      subkind_is "a boxed float has no tagged integers"
        (K.create Boxed_float nullable)
        No_tagged_ints (block Boxed_float);
      subkind_is "a float block has no tagged integers"
        (K.create (Float_block { num_fields = 2 }) nullable)
        No_tagged_ints
        (block (Float_block { num_fields = 2 }));
      (let elements = K.scannable_class (value Nullable) in
       subkind_is "an array has no tagged integers"
         (K.create (Value_array elements) nullable)
         No_tagged_ints
         (block (Value_array elements)));
      (let shapes : K.Non_null_value_subkind.t list =
         [ Boxed_float32;
           Boxed_float;
           Boxed_int32;
           Boxed_int64;
           Boxed_nativeint;
           Boxed_vec128;
           Boxed_vec256;
           Boxed_vec512;
           Boxed_mask;
           Float_array;
           Value_array (K.scannable_class tagged_integer);
           Generic_array;
           Unboxed_float32_array;
           Untagged_int_array;
           Untagged_int8_array;
           Untagged_int16_array;
           Unboxed_int32_array;
           Unboxed_int64_array;
           Unboxed_nativeint_array;
           Unboxed_vec128_array;
           Unboxed_vec256_array;
           Unboxed_vec512_array;
           Unboxed_mask_array;
           Unboxed_product_array ]
       in
       List.iter
         (fun shape ->
           subkind_is "a block of known shape has that shape"
             (K.create shape nullable) No_tagged_ints (block shape))
         shapes);
      subkind_is
        "the constant constructors of a variant are its tagged integers"
        (K.variant ~consts ~non_consts nullable)
        (Tagged_ints consts)
        (block (Variant { non_consts }));
      subkind_is "a variant with only constant constructors"
        (K.variant ~consts ~non_consts:no_tags nullable)
        (Tagged_ints consts) No_blocks;
      subkind_is
        "a variant with only non-constant constructors has no tagged integers"
        (K.variant ~consts:no_ints ~non_consts nullable)
        No_tagged_ints
        (block (Variant { non_consts }));
      subkind_is "a variant with no constructors"
        (K.variant ~consts:no_ints ~non_consts:no_tags nullable)
        No_tagged_ints No_blocks;
      (* Only the tags are looked at. With the field kind that has no value, no
         block has the shape, and the variant still has [Blocks]. With the field
         kind that has only null, the block exists. *)
      List.iter
        (fun field_nullable ->
          let non_consts =
            tags
              [ ( 0,
                  fields
                    [ K.variant ~consts:no_ints ~non_consts:no_tags
                        field_nullable ] ) ]
          in
          subkind_is
            "a variant with a tag has Blocks, whatever its fields may hold"
            (K.variant ~consts:no_ints ~non_consts nullable)
            No_tagged_ints
            (block (Variant { non_consts })))
        [K.Nullable.Nullable; K.Nullable.Non_nullable])
    [K.Nullable.Nullable; K.Nullable.Non_nullable];
  check "any_value is any value or null" (K.equal K.any_value (value Nullable));
  check "any_non_null_value is any value but null"
    (K.equal K.any_non_null_value (value Non_nullable));
  check "tagged_immediate is a tagged integer"
    (K.equal K.tagged_immediate tagged_integer);
  check "boxed_float is a boxed float"
    (K.equal K.boxed_float (K.create Boxed_float Non_nullable));
  let refused f =
    match f () with _ -> false | exception Misc.Fatal_error -> true
  in
  check "value_subkind refuses a kind that is not a value"
    (refused (fun () -> K.value_subkind K.naked_float));
  check "scannable_class refuses a kind that is not a value"
    (refused (fun () -> K.scannable_class K.naked_float));
  check "a tagged integer is a tagged integer or null"
    (K.is_tagged_int_or_null tagged_integer);
  check "a tagged integer or null is a tagged integer or null"
    (K.is_tagged_int_or_null tagged_integer_or_null);
  check "a value that may be a block that the GC does not manage is not"
    (not (K.is_tagged_int_or_null (gc_ignorable_value Nullable)));
  check "a value that may be any block is not"
    (not (K.is_tagged_int_or_null (value Non_nullable)));
  check "a variant with only constant constructors is a tagged integer or null"
    (List.for_all
       (fun nullable ->
         K.is_tagged_int_or_null
           (K.variant ~consts:(ints [0; 1]) ~non_consts:no_tags nullable))
       [K.Nullable.Nullable; K.Nullable.Non_nullable]);
  check "the kind of Lambda.layout_bool is a tagged integer or null"
    (K.is_tagged_int_or_null
       (K.from_lambda_values_and_unboxed_numbers_only Lambda.layout_bool
          ~machine_width:Sixty_four));
  check "a kind that is not a value is not a tagged integer or null"
    (not (K.is_tagged_int_or_null K.naked_float));
  check "the reaper keeps a kind that is not a value"
    (K.equal
       (Flambda2_reaper.Types_rewriter.erase_subkind K.naked_float)
       K.naked_float)

(* The type of an unknown value of the variant with no constructors. *)

let typing_env =
  T.Typing_env.create ~resolver:(fun _ -> None) ~machine_width:Sixty_four

let () =
  let unknown nullable =
    T.unknown_with_subkind ~machine_width:Sixty_four
      (K.variant ~consts:no_ints ~non_consts:no_tags nullable)
  in
  check "the variant with no constructors has no value"
    (T.is_bottom typing_env (unknown Non_nullable));
  check "the variant with no constructors, or null, has a value"
    (not (T.is_bottom typing_env (unknown Nullable)));
  check "a value of the variant with no constructors, or null, is null"
    (match T.prove_is_null typing_env (unknown Nullable) with
    | Proved is_null -> is_null
    | Unknown -> false)

(* [compatible] on the variant with no constructors, or null. Its only value is
   null. *)

let () =
  let only_null = K.variant ~consts:no_ints ~non_consts:no_tags Nullable in
  check "null alone may be used as a boxed float or null"
    (K.compatible only_null ~when_used_at:(K.create Boxed_float Nullable));
  check "null alone may not be used as a tagged integer"
    (not (K.compatible only_null ~when_used_at:K.tagged_immediate))

(* [compatible]. Each kind has a letter. The row of a kind has one character for
   each kind, in the order of the letters: [y] if [compatible] answers [true]
   for the kind of the row used at the kind of the column, and [.] if it answers
   [false].

   The table records what [compatible] answers on these kinds, right or not, so
   that a change to an answer shows as a change to the table. *)

let table_kinds =
  let block0 field = K.variant ~consts:no_ints ~non_consts:(tags [0, field]) in
  [ 'a', value Nullable;
    'b', value Non_nullable;
    'c', gc_ignorable_value Nullable;
    'd', gc_ignorable_value Non_nullable;
    'e', tagged_integer_or_null;
    'f', tagged_integer;
    (* A variant with the constant constructors 0 and 1. *)
    'g', K.variant ~consts:(ints [0; 1]) ~non_consts:no_tags Non_nullable;
    (* With the constant constructor 0. *)
    'h', K.variant ~consts:(ints [0]) ~non_consts:no_tags Non_nullable;
    (* With the constant constructors 0 and 1 and a block of tag 0. *)
    ( 'i',
      K.variant
        ~consts:(ints [0; 1])
        ~non_consts:(tags [0, Undetermined])
        Non_nullable );
    (* A variant with a block of tag 0. *)
    'j', block0 Undetermined Non_nullable;
    (* The same, or null. *)
    'k', block0 Undetermined Nullable;
    (* With blocks of tags 0 and 1. *)
    ( 'l',
      K.variant ~consts:no_ints
        ~non_consts:(tags [0, Undetermined; 1, Undetermined])
        Non_nullable );
    (* With a block of tag 0 whose field is a tagged integer. *)
    'm', block0 (fields [tagged_integer]) Non_nullable;
    (* Whose field is a tagged integer or null. *)
    'n', block0 (fields [tagged_integer_or_null]) Non_nullable;
    (* Whose field is any value or null. *)
    'o', block0 (fields [value Nullable]) Non_nullable;
    (* Whose field is the constant constructor 0. *)
    ( 'p',
      block0
        (fields [K.variant ~consts:(ints [0]) ~non_consts:no_tags Non_nullable])
        Non_nullable );
    (* A variant with no constructors. *)
    'q', K.variant ~consts:no_ints ~non_consts:no_tags Non_nullable;
    'r', K.boxed_float;
    's', K.create Boxed_float Nullable;
    't', K.boxed_int32;
    'u', K.float_block ~num_fields:2;
    'v', K.float_array;
    (* An array of tagged integers. *)
    'w', K.create (Value_array (K.scannable_class tagged_integer)) Non_nullable;
    'x', K.value_array;
    'y', K.generic_array;
    'z', K.create Unboxed_float32_array Non_nullable;
    'A', K.create Unboxed_int64_array Non_nullable;
    'B', K.naked_float;
    (* A variant with a block of tag 0 whose field is a naked float. No compiled
       program has such a kind: the shape of the block says that its fields are
       values. Its column shows whether [compatible] looks at the kinds of
       fields. *)
    'C', block0 (fields [K.naked_float]) Non_nullable ]

(* Every kind of the table has a syntax of its own, and the kind built from that
   syntax is the same kind. *)

let () =
  List.iter
    (fun (letter, kind) ->
      match K.kind kind with
      | Naked_number _ | Region | Rec_info -> ()
      | Value ->
        let nullable = K.nullable kind in
        let rebuilt =
          match K.syntax kind with
          | Class cls -> Some (K.of_scannable_class cls)
          | Shaped (Block shape) -> Some (K.create shape nullable)
          | Shaped (Variant { consts; non_consts }) ->
            Some (K.variant ~consts ~non_consts nullable)
          | Unabbreviated _ -> None
        in
        check
          (Printf.sprintf "kind %c is the kind built from its syntax" letter)
          (match rebuilt with
          | Some rebuilt -> K.equal rebuilt kind
          | None -> false))
    table_kinds;
  let kind letter = List.assoc letter table_kinds in
  check
    "a variant with blocks and no constant constructor is written as a block"
    (match[@warning "-fragile-match"] K.syntax (kind 'j') with
    | Shaped (Block (Variant { non_consts })) ->
      Tag.Scannable.Map.equal ( = ) non_consts (tags [0, Undetermined])
    | _ -> false);
  check
    "a variant with constant constructors and blocks is written as a variant"
    (match K.syntax (kind 'i') with
    | Shaped (Variant { consts; non_consts }) ->
      Target_ocaml_int.Set.equal consts (ints [0; 1])
      && Tag.Scannable.Map.equal ( = ) non_consts (tags [0, Undetermined])
    | Shaped (Block _) | Class _ | Unabbreviated _ -> false);
  check "the variant with no constructors is written as a variant"
    (match K.syntax (kind 'q') with
    | Shaped (Variant { consts; non_consts }) ->
      Target_ocaml_int.Set.is_empty consts
      && Tag.Scannable.Map.is_empty non_consts
    | Shaped (Block _) | Class _ | Unabbreviated _ -> false)

(* The class that the elements of an array of values are proved to be in. *)

let () =
  let elements_are kind expected =
    match
      ( T.meet_is_array_of_values typing_env
          (T.mutable_array ~element_kind:(Ok kind)
             ~length:T.any_tagged_immediate
             Flambda2_bound_identifiers.Alloc_mode.For_types.heap),
        expected )
    with
    | Known_result cls, Some expected ->
      Scannable.Class.equal cls (K.scannable_class expected)
    | Invalid, None -> true
    | Known_result _, None | Invalid, Some _ | Need_meet, _ -> false
  in
  let kind letter = List.assoc letter table_kinds in
  check "an array of tagged integers"
    (elements_are (kind 'f') (Some tagged_integer));
  check "an array of tagged integers or null"
    (elements_are (kind 'e') (Some tagged_integer_or_null));
  check "an array of the constant constructors 0 and 1"
    (elements_are (kind 'g') (Some tagged_integer));
  check "an array of the kind with no value"
    (elements_are (kind 'q')
       (Some (K.of_scannable_class Scannable.Class.bottom)));
  check "an array of the variant with no constructors, or null"
    (elements_are
       (K.variant ~consts:no_ints ~non_consts:no_tags Nullable)
       (Some
          (K.of_scannable_class
             (Scannable.Class.create ~may_be_tagged_int:false ~may_be_null:true
                ~may_be_ooh_block:false ~may_be_heap_block:false))));
  check "an array of values that may be blocks that the GC does not manage"
    (elements_are (kind 'd') (Some (gc_ignorable_value Non_nullable)));
  check "an array of any values but null"
    (elements_are (kind 'b') (Some (value Non_nullable)));
  check "an array of any values"
    (elements_are (kind 'a') (Some (value Nullable)));
  check "an array of naked floats is not an array of values"
    (elements_are (kind 'B') None)

let compatible_table =
  [ "  abcdefghijklmnopqrstuvwxyzABC";
    "a y............................";
    "b yy...........................";
    "c y.y..........................";
    "d yyyy.........................";
    "e y.y.y........................";
    "f yyyyyy.......................";
    "g yyyyyyy.y....................";
    "h yyyyyyyyy....................";
    "i yy......y....................";
    "j yy......yyy..................";
    "k y.........y..................";
    "l yy.........y.................";
    "m yy......yyy.yyy..............";
    "n yy......yyy..yy..............";
    "o yy......yyy...y..............";
    "p yy......yyy.yyyy.............";
    "q yyyyyyyyyyyyyyyyyyyyyyyyyyy.y";
    "r yy...............yy..........";
    "s y.................y..........";
    "t yy.................y.........";
    "u yy..................y........";
    "v yy...................y..y....";
    "w yy....................yyy....";
    "x yy.....................yy....";
    "y yy......................y....";
    "z yy.......................y...";
    "A yy........................y..";
    "B ...........................y.";
    "C yy......yyy.................y" ]

let () =
  let letters = String.of_seq (List.to_seq (List.map fst table_kinds)) in
  let row (letter, kind) =
    Printf.sprintf "%c %s" letter
      (String.concat ""
         (List.map
            (fun (_, when_used_at) ->
              if K.compatible kind ~when_used_at then "y" else ".")
            table_kinds))
  in
  let table = ("  " ^ letters) :: List.map row table_kinds in
  if not (List.equal String.equal table compatible_table)
  then (
    List.iter prerr_endline table;
    failwith "compatible")

(* Kinds that are built from a record or from a class. Most of them have no
   syntax in fexpr, so no program can have them. For each: its syntax, how it is
   printed, the type of an unknown value, the field kind of a store, and the
   kind that the reaper erases it to. *)

type syntax =
  | Class
  | Unabbreviated
  | Other_syntax

type unknown_type =
  | Unknown_type
  | Bottom_type
  | Other_type

let () =
  List.iter
    (fun cls ->
      check "of_scannable_class gives a kind of exactly the class"
        (Scannable.Class.equal
           (K.scannable_class (K.of_scannable_class cls))
           cls))
    Scannable.Class.all;
  let record ?(null = false) tagged_ints blocks : K.Value_subkind.t =
    { null; tagged_ints; blocks }
  in
  let anywhere (shape : K.Non_null_value_subkind.t option) : _ Scannable.blocks
      =
    Blocks { location = Ooh_or_heap; shape }
  in
  let heap (shape : K.Non_null_value_subkind.t option) : _ Scannable.blocks =
    Blocks { location = Heap; shape }
  in
  let no_constructors = record No_tagged_ints No_blocks in
  check "an empty set and an empty map are stored as no integers and no blocks"
    (K.value_subkind
       (K.of_value_subkind
          (record (Tagged_ints no_ints)
             (anywhere (Some (Variant { non_consts = no_tags })))))
    = no_constructors);
  check "create gives no blocks for a variant shape with an empty map"
    (K.value_subkind (K.create (Variant { non_consts = no_tags }) Non_nullable)
    = no_constructors);
  let print kind =
    Flambda2_ui.Flambda_colours.without_colours ~f:(fun () ->
        Format.asprintf "%a" K.print kind)
  in
  let any_non_null = K.value_subkind K.any_non_null_value in
  let case name (subkind : K.Value_subkind.t) syntax printed unknown_type
      (field_kind : Flambda2_terms.Flambda_primitive.Block_access_field_kind.t)
      (erased : K.Value_subkind.t) =
    let kind = K.of_value_subkind subkind in
    let check what holds = check (name ^ ": " ^ what) holds in
    check "of_value_subkind keeps the record" (K.value_subkind kind = subkind);
    check "syntax"
      (match K.syntax kind, syntax with
      | Class _, Class | Unabbreviated _, Unabbreviated -> true
      | Shaped _, Other_syntax -> true
      | Class _, (Unabbreviated | Other_syntax)
      | Unabbreviated _, (Class | Other_syntax)
      | Shaped _, (Class | Unabbreviated) ->
        false);
    if not (String.equal (print kind) printed)
    then failwith (Printf.sprintf "%s: printed as %s" name (print kind));
    check "type of an unknown value"
      (let ty = T.unknown_with_subkind ~machine_width:Sixty_four kind in
       match unknown_type with
       | Unknown_type -> T.is_unknown_maybe_null typing_env ty
       | Bottom_type -> T.is_bottom typing_env ty
       | Other_type ->
         (not (T.is_unknown_maybe_null typing_env ty))
         && not (T.is_bottom typing_env ty));
    check "field kind"
      (Flambda2_terms.Flambda_primitive.Block_access_field_kind.compare
         (Flambda2_terms.Flambda_primitive.Block_access_field_kind.from_kind
            kind)
         field_kind
      = 0);
    check "may be a block that the GC manages"
      (Bool.equal
         (K.must_be_gc_scannable kind)
         (Scannable.Class.may_be_heap_block (Scannable.to_class subkind)));
    check "erased by the reaper"
      (K.value_subkind (Flambda2_reaper.Types_rewriter.erase_subkind kind)
      = erased)
  in
  case "the variant with no constructors" no_constructors Other_syntax
    "𝕍=Variant((consts ({ })) (non_consts ({})))" Bottom_type Any_value
    (record Any_tagged_int No_blocks);
  case "the variant with no constructors, or null"
    (record ~null:true No_tagged_ints No_blocks)
    Other_syntax "𝕍?=Variant((consts ({ })) (non_consts ({})))" Other_type
    Any_value
    (record ~null:true Any_tagged_int No_blocks);
  case "a set of tagged integers"
    (record (Tagged_ints (ints [0; 1])) No_blocks)
    Other_syntax "𝕍=Variant((consts ({ 0 1 })) (non_consts ({})))" Other_type
    Any_value any_non_null;
  case "a tagged integer or a block that the GC manages"
    (record Any_tagged_int (heap None))
    Class "𝕍=tagged_int|heap_block" Unknown_type Any_value
    (record Any_tagged_int (heap None));
  case "a block"
    (record No_tagged_ints (anywhere None))
    Class "𝕍=ooh_block|heap_block" Unknown_type Any_value any_non_null;
  case "a block that the GC manages, or null"
    (record ~null:true No_tagged_ints (heap None))
    Class "𝕍=null|heap_block" Unknown_type Any_value
    (record ~null:true Any_tagged_int (heap None));
  case "a tagged integer or a boxed float"
    (record Any_tagged_int (anywhere (Some Boxed_float)))
    Unabbreviated "𝕍=(tagged_int|block=boxed_ℕ𝕗)" Unknown_type Any_value
    any_non_null;
  case "a boxed float that the GC manages"
    (record No_tagged_ints (heap (Some Boxed_float)))
    Unabbreviated "𝕍=(heap_block=boxed_ℕ𝕗)" Other_type Any_value any_non_null;
  case "the constant constructor 0 or a block"
    (record (Tagged_ints (ints [0])) (anywhere None))
    Unabbreviated "𝕍=(consts ({ 0 })|block)" Unknown_type Any_value any_non_null;
  case "a tagged integer, a block of tag 0, or null"
    (record ~null:true Any_tagged_int
       (anywhere (Some (Variant { non_consts = tags [0, Undetermined] }))))
    Unabbreviated "𝕍?=(tagged_int|block=Variant(non_consts ({(0 ?)})))"
    Other_type Any_value
    (K.value_subkind K.any_value);
  case "a boxed float that the GC does not manage"
    (record No_tagged_ints
       (Blocks { location = Ooh; shape = Some Boxed_float }))
    Unabbreviated "𝕍=(ooh_block=boxed_ℕ𝕗)" Other_type Any_value any_non_null;
  let unknown subkind =
    T.unknown_with_subkind ~machine_width:Sixty_four
      (K.of_value_subkind subkind)
  in
  check "a block that the GC manages, or null, is not proved to be non-null"
    (match
       T.prove_is_null typing_env
         (unknown (record ~null:true No_tagged_ints (heap None)))
     with
    | Proved is_null -> is_null
    | Unknown -> true);
  check "a boxed float that the GC manages is proved to be a boxed float"
    (match
       T.prove_is_a_boxed_float typing_env
         (unknown (record No_tagged_ints (heap (Some Boxed_float))))
     with
    | Proved () -> true
    | Unknown -> false);
  (* The syntax and the printed text of the kind of each class. *)
  List.iter
    (fun cls ->
      let kind = K.of_scannable_class cls in
      let has_a_name =
        Scannable.Class.may_be_tagged_int cls
        && (Scannable.Class.may_be_ooh_block cls
           || not (Scannable.Class.may_be_heap_block cls))
      in
      match K.syntax kind with
      | Class syntax_cls ->
        check "the syntax of a class is the class"
          (Scannable.Class.equal syntax_cls cls);
        if not has_a_name
        then
          check "a class without a name is printed as the class"
            (String.equal (print kind)
               (Format.asprintf "𝕍=%a" Scannable.Class.print cls))
      | Shaped (Variant _) ->
        check "a class with no value but null is a variant with no constructors"
          (Scannable.Class.le cls
             (Scannable.Class.create ~may_be_tagged_int:false ~may_be_null:true
                ~may_be_ooh_block:false ~may_be_heap_block:false))
      | Shaped (Block _) | Unabbreviated _ ->
        check "a class is not written as a shape" false)
    Scannable.Class.all

(* The answers of [K.meet] and [K.join]. *)

let class_kind ?(tagged_int = false) ?(null = false) ?(ooh_block = false)
    ?(heap_block = false) () =
  K.of_scannable_class
    (Scannable.Class.create ~may_be_tagged_int:tagged_int ~may_be_null:null
       ~may_be_ooh_block:ooh_block ~may_be_heap_block:heap_block)

let consts consts =
  K.variant ~consts:(ints consts) ~non_consts:no_tags Non_nullable

(* A variant with one non-constant constructor, of this tag and with these
   fields. *)
let block_of_fields ~tag kinds =
  K.variant ~consts:no_ints ~non_consts:(tags [tag, fields kinds]) Non_nullable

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

(* The block shape of a kind, as a kind, if it is known. *)
let shape_kind kind =
  match K.kind kind with
  | Naked_number _ | Region | Rec_info -> None
  | Value -> (
    match (K.value_subkind kind).blocks with
    | Blocks { shape = Some shape; location = _ } ->
      Some (K.create shape Non_nullable)
    | Blocks { shape = None; location = _ } | No_blocks -> None)

(* The blocks of a kind, as a kind, if their shape is known. *)
let blocks_of_known_shape kind =
  match K.kind kind with
  | Naked_number _ | Region | Rec_info -> None
  | Value -> (
    let subkind = K.value_subkind kind in
    match subkind.blocks with
    | Blocks { shape = Some _; location = _ } ->
      Some
        (K.of_value_subkind
           { subkind with null = false; tagged_ints = No_tagged_ints })
    | Blocks { shape = None; location = _ } | No_blocks -> None)

(* Whether both kinds have a block shape and neither shape may be used as the
   other. [K.meet] and [K.join] are then not always the best bounds. *)
let shapes_are_incomparable kind1 kind2 =
  match shape_kind kind1, shape_kind kind2 with
  | Some shape1, Some shape2 -> incomparable shape1 shape2
  | None, (None | Some _) | Some _, None -> false

(* The class of the elements, if the blocks of a kind are known to be arrays of
   values. *)
let class_of_array_of_values kind =
  match K.kind kind with
  | Naked_number _ | Region | Rec_info -> None
  | Value -> (
    match[@warning "-fragile-match"] (K.value_subkind kind).blocks with
    | Blocks { shape = Some (Value_array cls); location = _ } -> Some cls
    | _ -> None)

(* The case in which [K.meet] keeps the block shape of its first argument: both
   kinds have blocks of known shapes, neither shape may be used as the other,
   the shapes are not both arrays of values, and the blocks of the two kinds
   have a meet. They have one if their locations overlap and [K.meet] does not
   find the shapes disjoint. The meet of two arrays of values is the array of
   the values that are of both classes, which may be used as either array. *)
let meet_keeps_first_shape kind1 kind2 =
  shapes_are_incomparable kind1 kind2
  && (match class_of_array_of_values kind1, class_of_array_of_values kind2 with
    | Some _, Some _ -> false
    | None, (None | Some _) | Some _, None -> true)
  &&
  match blocks_of_known_shape kind1, blocks_of_known_shape kind2 with
  | Some blocks1, Some blocks2 -> Option.is_some (K.meet blocks1 blocks2)
  | None, (None | Some _) | Some _, None -> false

(* [K.meet] answers its first argument, in both orders. The answer is the kind
   itself, which the meet of two array types needs to answer "left input". *)
let meet_is_first kind1 kind2 =
  let is_first kind1 kind2 =
    match K.meet kind1 kind2 with
    | Some meet -> K.equal meet kind1
    | None -> false
  in
  is_first kind1 kind2 && is_first kind2 kind1

let bottom = K.of_scannable_class Scannable.Class.bottom

let null_only = class_kind ~null:true ()

let tagged_integer_or_ooh_block = class_kind ~tagged_int:true ~ooh_block:true ()

let tagged_integer_or_heap_block =
  class_kind ~tagged_int:true ~heap_block:true ()

let any_block = class_kind ~ooh_block:true ~heap_block:true ()

let any_block_or_null =
  class_kind ~null:true ~ooh_block:true ~heap_block:true ()

(* An array of values of the class of the given kind. *)
let array_of kind = K.create (Value_array (K.scannable_class kind)) Non_nullable

let () =
  check "null is not a tagged integer" (incomparable null_only tagged_integer);
  check "nothing is both null and a tagged integer"
    (meet_is null_only tagged_integer None);
  check "null may be used as a tagged integer or null"
    (K.compatible null_only ~when_used_at:tagged_integer_or_null);
  check "a tagged integer or null that is not null is a tagged integer"
    (meet_is tagged_integer_or_null tagged_integer (Some tagged_integer));
  check "the join of null and the tagged integers has both"
    (join_is null_only tagged_integer (Some tagged_integer_or_null))

let () =
  check "classes that overlap are incomparable"
    (incomparable tagged_integer_or_ooh_block tagged_integer_or_heap_block);
  check "classes that overlap meet at what they share"
    (meet_is tagged_integer_or_ooh_block tagged_integer_or_heap_block
       (Some tagged_integer))

let () =
  check "sets of integers that overlap are incomparable"
    (incomparable (consts [0; 1]) (consts [1; 2]));
  check "sets of integers that overlap meet at what they share"
    (meet_is (consts [0; 1]) (consts [1; 2]) (Some (consts [1])));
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
    && meet_is_first K.boxed_vec128 tupled_vec128);
  check "two shapes that may be null and have no block in common share null"
    (meet_is
       (K.create Boxed_float Nullable)
       (K.create Boxed_int32 Nullable)
       (Some null_only));
  check "variants with different tags have no block in common"
    (meet_is (block ~tag:0 ~num_fields:1) (block ~tag:1 ~num_fields:1) None);
  check "variants that share one of their tags may have a block in common"
    (let blocks tags_of_blocks =
       K.variant ~consts:no_ints
         ~non_consts:
           (tags
              (List.map (fun tag -> tag, fields [K.any_value]) tags_of_blocks))
         Non_nullable
     in
     incomparable (blocks [0; 1]) (blocks [1; 2])
     && meet_is_first (blocks [0; 1]) (blocks [1; 2]));
  (* No block has one field and two, and no block has a boxed float and a boxed
     integer in the same field. But [K.meet] does not compare the fields of two
     variants and so does not answer [None]. *)
  check "the meet of variants with one tag and different fields is the first"
    (incomparable (block ~tag:0 ~num_fields:1) (block ~tag:0 ~num_fields:2)
    && meet_is_first (block ~tag:0 ~num_fields:1) (block ~tag:0 ~num_fields:2)
    && incomparable
         (block_of_fields ~tag:0 [K.boxed_float])
         (block_of_fields ~tag:0 [K.boxed_int64])
    && meet_is_first
         (block_of_fields ~tag:0 [K.boxed_float])
         (block_of_fields ~tag:0 [K.boxed_int64]));
  check "float blocks of different sizes are different blocks"
    (meet_is (K.float_block ~num_fields:2) (K.float_block ~num_fields:3) None);
  check "an empty array is a float array and an array of values"
    (incomparable K.float_array K.value_array
    && meet_is_first K.float_array K.value_array);
  check "a meet that keeps the first shape has only the values of both kinds"
    (meet_is
       (K.variant
          ~consts:(ints [0; 1])
          ~non_consts:(tags [0, fields [K.any_value]])
          Nullable)
       (K.variant
          ~consts:(ints [1; 2])
          ~non_consts:(tags [0, fields [K.any_value; K.any_value]])
          Non_nullable)
       (Some
          (K.variant ~consts:(ints [1])
             ~non_consts:(tags [0, fields [K.any_value]])
             Non_nullable)));
  (* The shapes are incomparable and [K.meet] does not find them disjoint, but
     no block is at both locations. *)
  check "a block that the GC manages is not a block that it does not manage"
    (let blocks (location : Scannable.Block_location.t)
         (shape : K.Non_null_value_subkind.t) =
       K.of_value_subkind
         { null = true;
           tagged_ints = No_tagged_ints;
           blocks = Blocks { location; shape = Some shape }
         }
     in
     let float_arrays = blocks Heap Float_array in
     let arrays_of_values =
       blocks Ooh (Value_array (K.scannable_class (value Nullable)))
     in
     incomparable float_arrays arrays_of_values
     && (not (meet_keeps_first_shape float_arrays arrays_of_values))
     && meet_is float_arrays arrays_of_values (Some null_only)
     && meet_is arrays_of_values float_arrays (Some null_only));
  check "a naked number and a value have no value in common and no join"
    (meet_is K.naked_float K.any_value None
    && join_is K.naked_float K.any_value None);
  check "a kind of naked numbers is its own meet and join"
    (meet_is K.naked_float K.naked_float (Some K.naked_float)
    && join_is K.naked_float K.naked_float (Some K.naked_float));
  check "different kinds of naked numbers have no value in common and no join"
    (meet_is K.naked_float K.naked_int32 None
    && join_is K.naked_float K.naked_int32 None);
  check "the join of incomparable shapes is any block"
    (join_is K.boxed_float K.boxed_int32 (Some any_block)
    && join_is
         (block ~tag:0 ~num_fields:1)
         (block ~tag:1 ~num_fields:1)
         (Some any_block)
    && join_is K.float_array K.value_array (Some any_block)
    && join_is
         (K.create Boxed_float Nullable)
         K.boxed_int32 (Some any_block_or_null))

(* Which pairs of block shapes [K.meet] knows to be disjoint: [.] where the meet
   is [None]. Two kinds of each group of shapes. *)

let shape_kinds =
  [ 'a', K.boxed_float;
    'b', K.boxed_int32;
    'c', K.boxed_vec128;
    'd', K.boxed_mask;
    'e', block ~tag:0 ~num_fields:1;
    'f', block ~tag:1 ~num_fields:1;
    'g', K.float_block ~num_fields:2;
    'h', K.float_block ~num_fields:3;
    'i', K.float_array;
    'j', K.generic_array;
    'k', kind_of_array (Punboxedfloatarray Unboxed_float32);
    'l', kind_of_array (Punboxedoruntaggedintarray Unboxed_int64) ]

let common_block_table =
  [ "  abcdefghijkl";
    "a y.........yy";
    "b .y........yy";
    "c ..y.yy..yyyy";
    "d ...yyy..yyyy";
    "e ..yyy...yyyy";
    "f ..yy.y..yyyy";
    "g ......y.yyyy";
    "h .......yyyyy";
    "i ..yyyyyyyyyy";
    "j ..yyyyyyyyyy";
    "k yyyyyyyyyyyy";
    "l yyyyyyyyyyyy" ]

let () =
  let letters = String.of_seq (List.to_seq (List.map fst shape_kinds)) in
  let row (letter, kind1) =
    Printf.sprintf "%c %s" letter
      (String.concat ""
         (List.map
            (fun (_, kind2) ->
              match K.meet kind1 kind2 with None -> "." | Some _ -> "y")
            shape_kinds))
  in
  let table = ("  " ^ letters) :: List.map row shape_kinds in
  if not (List.equal String.equal table common_block_table)
  then (
    List.iter prerr_endline table;
    failwith "meet of block shapes")

let () =
  check "an array of tagged integers may be used as an array of a larger class"
    (K.compatible (array_of tagged_integer)
       ~when_used_at:(array_of tagged_integer_or_null));
  check "an array of a class may not be used as an array of a smaller class"
    (not
       (K.compatible
          (array_of tagged_integer_or_null)
          ~when_used_at:(array_of tagged_integer)));
  check "an array of values of any class may be used as an array of any values"
    (K.compatible
       (array_of tagged_integer_or_ooh_block)
       ~when_used_at:K.value_array);
  check "an array of values may be used as a generic array"
    (K.compatible (array_of tagged_integer) ~when_used_at:K.generic_array);
  check "a generic array may not be used as an array of values"
    (not (K.compatible K.generic_array ~when_used_at:K.value_array));
  check "arrays of classes that overlap are incomparable"
    (incomparable
       (array_of tagged_integer_or_ooh_block)
       (array_of tagged_integer_or_heap_block));
  check "arrays of classes that overlap meet at an array of what they share"
    (meet_is
       (array_of tagged_integer_or_ooh_block)
       (array_of tagged_integer_or_heap_block)
       (Some (array_of tagged_integer)));
  check "the empty array is an array of each of two classes that share no value"
    (meet_is (array_of null_only) (array_of tagged_integer)
       (Some (array_of bottom)));
  check "an array of values that is a generic array is that array of values"
    (meet_is (array_of tagged_integer) K.generic_array
       (Some (array_of tagged_integer)));
  check "the join of arrays of values is an array of the join of the classes"
    (join_is (array_of null_only) (array_of tagged_integer)
       (Some (array_of tagged_integer_or_null)));
  check "the join of an array of values and a generic array is a generic array"
    (join_is (array_of tagged_integer) K.generic_array (Some K.generic_array));
  check "an array of values is not a tagged integer"
    (meet_is (array_of tagged_integer) tagged_integer None)

let () =
  let kinds =
    [ bottom;
      null_only;
      tagged_integer;
      tagged_integer_or_null;
      tagged_integer_or_ooh_block;
      tagged_integer_or_heap_block;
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
      array_of tagged_integer;
      array_of tagged_integer_or_null;
      array_of tagged_integer_or_ooh_block;
      array_of tagged_integer_or_heap_block;
      K.generic_array;
      K.any_non_null_value;
      K.any_value ]
    @ arrays_of_unboxed_elements
  in
  let has_values kind = not (K.equal kind bottom) in
  List.iter
    (fun kind1 ->
      let check property kinds holds =
        if not holds
        then
          Misc.fatal_errorf "%s:@ %a" property
            (Format.pp_print_list ~pp_sep:Format.pp_print_space K.print)
            (kind1 :: kinds)
      in
      check "compatible is reflexive" []
        (K.compatible kind1 ~when_used_at:kind1);
      check "bottom may be used as any kind" []
        (K.compatible bottom ~when_used_at:kind1);
      check "no value is of the bottom kind" [] (meet_is bottom kind1 None);
      List.iter
        (fun kind2 ->
          let check property kinds = check property (kind2 :: kinds) in
          let meet = K.meet kind1 kind2 in
          let keeps_first_shape = meet_keeps_first_shape kind1 kind2 in
          check "meet is commutative, unless it keeps the first shape" []
            (keeps_first_shape || meet_is kind2 kind1 meet);
          (match meet with
          | None ->
            check "kinds with no value in common are incomparable" []
              ((not (has_values kind1 && has_values kind2))
              || incomparable kind1 kind2)
          | Some meet ->
            check "the meet of a kind and a larger kind is the kind" []
              ((not (K.compatible kind1 ~when_used_at:kind2))
              || K.equal meet kind1);
            check "a meet is below its first argument" []
              (K.compatible meet ~when_used_at:kind1);
            check
              "a meet is below its second argument if and only if it does not \
               keep the first shape"
              []
              (Bool.equal keeps_first_shape
                 (not (K.compatible meet ~when_used_at:kind2)));
            check "a meet that keeps the first shape has that shape" []
              ((not keeps_first_shape)
              ||
              match shape_kind meet, shape_kind kind1 with
              | Some shape, Some shape1 -> same_values shape shape1
              | None, (None | Some _) | Some _, None -> false));
          (match
             class_of_array_of_values kind1, class_of_array_of_values kind2
           with
          | Some cls1, Some cls2 ->
            check
              "the meet of two arrays of values is below both and is the array \
               of the values that are of both classes"
              []
              (match meet with
              | None -> false
              | Some meet -> (
                K.compatible meet ~when_used_at:kind1
                && K.compatible meet ~when_used_at:kind2
                &&
                match class_of_array_of_values meet with
                | Some cls ->
                  Scannable.Class.equal cls (Scannable.Class.glb cls1 cls2)
                | None -> false));
            check
              "the join of two arrays of values is the array of the values \
               that are of either class"
              []
              (match K.join kind1 kind2 with
              | None -> false
              | Some join -> (
                match class_of_array_of_values join with
                | Some cls ->
                  Scannable.Class.equal cls (Scannable.Class.lub cls1 cls2)
                | None -> false))
          | None, (None | Some _) | Some _, None -> ());
          List.iter
            (fun kind3 ->
              if
                has_values kind3
                && K.compatible kind3 ~when_used_at:kind1
                && K.compatible kind3 ~when_used_at:kind2
              then
                check "a kind below two kinds is below their meet" [kind3]
                  (match meet with
                  | None -> false
                  | Some meet -> K.compatible kind3 ~when_used_at:meet))
            kinds;
          match K.join kind1 kind2 with
          | None -> check "value kinds have a join" [] false
          | Some join ->
            check "join is commutative" [] (join_is kind2 kind1 (Some join));
            check "a join is above its arguments" []
              (K.compatible kind1 ~when_used_at:join
              && K.compatible kind2 ~when_used_at:join);
            check "the join of a kind and a larger kind is the larger kind" []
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
                    [kind3]
                    (shapes_are_incomparable kind1 kind2
                    || K.compatible join ~when_used_at:kind3))
              kinds)
        kinds)
    kinds
