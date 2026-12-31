(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2018--2021 OCamlPro SAS                                    *)
(*   Copyright 2018--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* CR mshinwell: enable warning fragile-match *)

[@@@ocaml.warning "-fragile-match"]

module Float32 = Numeric_types.Float32_by_bit_pattern
module Float = Numeric_types.Float_by_bit_pattern
module Int8 = Numeric_types.Int8
module Int16 = Numeric_types.Int16
module Int32 = Numeric_types.Int32
module Int64 = Numeric_types.Int64
module K = Flambda_kind
module TE = Typing_env
module TG = Type_grammar

let is_bottom = Expand_head.is_bottom

let expand_head env ty =
  Expand_head.expand_head env ty |> Expand_head.Expanded_type.descr_oub

let wrong_kind kind_string t default =
  if Flambda_features.kind_checks ()
  then Misc.fatal_errorf "Kind error: expected [%s]:@ %a" kind_string TG.print t
  else default

type 'a meet_shortcut =
  | Known_result of 'a
  | Need_meet
  | Invalid

type 'a proof_of_property =
  | Proved of 'a
  | Unknown

type 'a generic_proof =
  | Proved of 'a
  | Unknown
  | Invalid

let as_meet_shortcut (p : _ generic_proof) : _ meet_shortcut =
  match p with
  | Proved x -> Known_result x
  | Unknown -> Need_meet
  | Invalid -> Invalid

let as_property (p : _ generic_proof) : _ proof_of_property =
  match p with Proved x -> Proved x | Unknown | Invalid -> Unknown

let gen_value_to_gen prove_gen env t : _ generic_proof =
  match expand_head env t with
  | Value Unknown -> Unknown
  | Value Bottom -> Invalid
  | Value (Ok { is_null = Maybe_null _; non_null = _ })
  | Value (Ok { is_null = Not_null; non_null = Unknown }) ->
    Unknown
  | Value (Ok { is_null = Not_null; non_null = Bottom }) -> Invalid
  | Value (Ok { is_null = Not_null; non_null = Ok head }) -> prove_gen env head
  | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
  | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _
  | Naked_vec128 _ | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Rec_info _
  | Region _ ->
    wrong_kind "Value" t (Invalid : _ generic_proof)

let gen_value_to_proof prove_gen env t : _ proof_of_property =
  match expand_head env t with
  | Value (Unknown | Bottom)
  | Value (Ok { is_null = Maybe_null _; non_null = _ })
  | Value (Ok { is_null = Not_null; non_null = Unknown | Bottom }) ->
    Unknown
  | Value (Ok { is_null = Not_null; non_null = Ok head }) ->
    as_property (prove_gen env head)
  | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
  | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _
  | Naked_vec128 _ | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Rec_info _
  | Region _ ->
    wrong_kind "Value" t (Unknown : _ proof_of_property)

let gen_value_to_meet prove_gen env t : _ meet_shortcut =
  match expand_head env t with
  | Value Unknown | Value (Ok { is_null = _; non_null = Unknown }) -> Need_meet
  | Value Bottom | Value (Ok { is_null = _; non_null = Bottom }) -> Invalid
  | Value (Ok { is_null = _; non_null = Ok head }) ->
    as_meet_shortcut (prove_gen env head)
  | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
  | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _
  | Naked_vec128 _ | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Rec_info _
  | Region _ ->
    wrong_kind "Value" t (Invalid : _ meet_shortcut)

let prove_equals_to_simple_of_kind env t kind : Simple.t proof_of_property =
  let original_kind = TG.kind t in
  if not (K.equal original_kind kind)
  then
    wrong_kind
      (Format.asprintf "%a" K.print kind)
      t
      (Unknown : _ proof_of_property)
  else
    (* CR pchambart: add TE.get_alias_opt *)
    match TG.get_alias_exn t with
    | exception Not_found -> (
      match TG.must_be_singleton t with
      | None -> Unknown
      | Some const -> Proved (Simple.const const))
    | simple -> (
      match
        TE.get_canonical_simple_exn env simple ~min_name_mode:Name_mode.normal
      with
      | exception Not_found -> Unknown
      | simple -> Proved simple)

(* Note: this function is used for simplifying Obj.is_int, so should not assume
   that the argument represents a variant, unless [variant_only] is [true] *)
let prove_is_int_generic_value ~variant_only env
    (value_head : TG.head_of_kind_value_non_null) : bool generic_proof =
  match value_head with
  | Variant blocks_imms -> (
    match blocks_imms.blocks, blocks_imms.immediates with
    | Unknown, Unknown -> Unknown
    | Unknown, Known imms ->
      if is_bottom env imms then Proved false else Unknown
    | Known blocks, Unknown ->
      if TG.Row_like_for_blocks.is_bottom blocks then Proved true else Unknown
    | Known blocks, Known imms ->
      if TG.Row_like_for_blocks.is_bottom blocks
      then if is_bottom env imms then Invalid else Proved true
      else if is_bottom env imms
      then Proved false
      else Unknown)
  | Mutable_block _ -> Proved false
  | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _
  | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
    if variant_only then Invalid else Proved false

let prove_is_int_generic ~variant_only env t =
  gen_value_to_gen (prove_is_int_generic_value ~variant_only) env t

let prove_is_int env t =
  gen_value_to_proof (prove_is_int_generic_value ~variant_only:false) env t

let meet_is_int_variant_only env t =
  gen_value_to_meet (prove_is_int_generic_value ~variant_only:true) env t

let prove_is_not_a_pointer_generic_value env t =
  match expand_head env t with
  | Value Unknown -> Unknown
  | Value Bottom -> Invalid
  | Value (Ok { is_null = Maybe_null _; non_null = Bottom }) -> Proved true
  | Value (Ok { is_null = Not_null; non_null = Bottom }) -> Invalid
  | Value (Ok { is_null = Maybe_null _ | Not_null; non_null = Unknown }) ->
    Unknown
  | Value (Ok { is_null; non_null = Ok head }) -> (
    match prove_is_int_generic_value ~variant_only:false env head, is_null with
    | Proved true, (Maybe_null _ | Not_null) -> Proved true
    | (Proved false | Unknown), Maybe_null _ | Unknown, Not_null -> Unknown
    | Proved false, Not_null -> Proved false
    | Invalid, _ -> Invalid (* Ought to be impossible. *))
  | _ -> wrong_kind "Value" t Invalid

let prove_is_not_a_pointer env t =
  as_property (prove_is_not_a_pointer_generic_value env t)

(* Note: this function returns a generic proof because we want to propagate the
   Invalid cases to prove_naked_immediates_generic, but it's not suitable for
   implementing [meet_get_tag] because it doesn't ignore the immediates part of
   the variant. *)
(* CR vlaviron: Switch result to Tag.Scannable *)
let prove_get_tag_generic_value env
    (value_head : TG.head_of_kind_value_non_null) : Tag.Set.t generic_proof =
  match value_head with
  | Variant blocks_imms -> (
    match blocks_imms.immediates with
    | Unknown -> Unknown
    | Known imms -> (
      if not (is_bottom env imms)
      then Unknown
      else
        match blocks_imms.blocks with
        | Unknown -> Unknown
        | Known blocks -> (
          (* CR mshinwell: maybe [all_tags] should return the [Invalid] case
             directly? *)
          match TG.Row_like_for_blocks.all_tags blocks with
          | Unknown -> Unknown
          | Known tags -> if Tag.Set.is_empty tags then Invalid else Proved tags
          )))
  | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ ->
    Unknown
  | Mutable_block _ -> Unknown
  | Closures _ -> Unknown
  | String _ -> Unknown
  | Array _ -> Unknown

let prove_get_tag_generic env t =
  gen_value_to_gen prove_get_tag_generic_value env t

let prove_get_tag env t = gen_value_to_proof prove_get_tag_generic_value env t

let prove_is_null_generic env t : _ generic_proof =
  match expand_head env t with
  | Value Unknown -> Unknown
  | Value Bottom -> Invalid
  | Value (Ok { non_null = Bottom; is_null = Not_null }) -> Invalid
  | Value (Ok { non_null = _; is_null = Not_null }) -> Proved false
  | Value (Ok { non_null = Bottom; is_null = _ }) -> Proved true
  | Value (Ok { non_null = Unknown | Ok _; is_null = Maybe_null _ }) -> Unknown
  | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
  | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _
  | Naked_vec128 _ | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Rec_info _
  | Region _ ->
    wrong_kind "Value" t (Invalid : _ generic_proof)

let prove_is_null env t = as_property (prove_is_null_generic env t)

let prove_naked_immediates_generic env t : Target_ocaml_int.Set.t generic_proof
    =
  let machine_width = TE.machine_width env in
  match expand_head env t with
  | Naked_immediate (Ok head) ->
    let these_immediates imms =
      if Target_ocaml_int.Set.is_empty imms then Invalid else Proved imms
    in
    let meet_these_immediates imms (proof : _ generic_proof) =
      match proof with
      | Proved imms' -> these_immediates (Target_ocaml_int.Set.inter imms imms')
      | Unknown -> these_immediates imms
      | Invalid -> Invalid
    in
    let meet_this_immediate imm proof =
      meet_these_immediates (Target_ocaml_int.Set.singleton imm) proof
    in
    let { TG.Head_of_kind_naked_immediate.naked_immediates; inverse_relations }
        =
      TG.Head_of_kind_naked_immediate.descr head
    in
    let proof : _ generic_proof =
      match naked_immediates with
      | Known imms -> these_immediates imms
      | Unknown -> Unknown
    in
    TG.Relation.Map.fold
      (fun relation names imms ->
        Name.Set.fold
          (fun name imms ->
            let ty = TG.alias_type_of K.value (Simple.name name) in
            match TG.Relation.descr relation with
            | Is_null -> (
              match prove_is_null_generic env ty with
              | Proved b ->
                meet_this_immediate (Target_ocaml_int.bool machine_width b) imms
              | Unknown -> imms
              | Invalid -> Invalid)
            | Is_int -> (
              match prove_is_int_generic ~variant_only:true env ty with
              | Proved b ->
                meet_this_immediate (Target_ocaml_int.bool machine_width b) imms
              | Unknown -> imms
              | Invalid -> Invalid)
            | Get_tag -> (
              match prove_get_tag_generic env ty with
              | Proved tags ->
                let is =
                  Tag.Set.fold
                    (fun tag is ->
                      Target_ocaml_int.Set.add
                        (Tag.to_targetint_31_63 machine_width tag)
                        is)
                    tags Target_ocaml_int.Set.empty
                in
                meet_these_immediates is imms
              | Unknown -> imms
              | Invalid -> Invalid))
          names imms)
      inverse_relations proof
  | Naked_immediate Unknown -> Unknown
  | Naked_immediate Bottom -> Invalid
  | Value _ | Naked_float _ | Naked_float32 _ | Naked_int8 _ | Naked_int16 _
  | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _ | Naked_vec128 _
  | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Rec_info _ | Region _ ->
    wrong_kind "Naked_immediate" t (Invalid : _ generic_proof)

let meet_naked_immediates env t =
  as_meet_shortcut (prove_naked_immediates_generic env t)

(* Note: for the equals_tagged_immediates functions, we write two different
   functions because the semantics are different, but both return generic proofs
   to leverage the wrappers for other kinds and or_null cases *)
let prove_equals_tagged_immediates_value env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Variant
      { immediates;
        blocks;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    match blocks with
    | Unknown -> Unknown
    | Known blocks ->
      if TG.Row_like_for_blocks.is_bottom blocks
      then
        match immediates with
        | Unknown -> Unknown
        | Known imms -> (
          match prove_naked_immediates_generic env imms with
          | Proved imms -> Proved imms
          | Invalid -> Proved Target_ocaml_int.Set.empty
          | Unknown -> Unknown)
      else Unknown)
  | Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
  | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
    Unknown

let prove_equals_tagged_immediates env t =
  gen_value_to_proof prove_equals_tagged_immediates_value env t

let meet_equals_tagged_immediates_value env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Variant
      { immediates;
        blocks = _;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    match immediates with
    | Unknown -> Unknown
    | Known imms -> prove_naked_immediates_generic env imms)
  | Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
  | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
    Invalid

let meet_equals_tagged_immediates env t =
  gen_value_to_meet meet_equals_tagged_immediates_value env t

let meet_equals_single_tagged_immediate env t : _ meet_shortcut =
  match meet_equals_tagged_immediates env t with
  | Known_result imms -> (
    match Target_ocaml_int.Set.get_singleton imms with
    | Some imm -> Known_result imm
    | None -> Need_meet)
  | Need_meet -> Need_meet
  | Invalid -> Invalid

type _ meet_naked_number_kind =
  | Float32 : Float32.Set.t meet_naked_number_kind
  | Float : Float.Set.t meet_naked_number_kind
  | Int8 : Int8.Set.t meet_naked_number_kind
  | Int16 : Int16.Set.t meet_naked_number_kind
  | Int32 : Int32.Set.t meet_naked_number_kind
  | Int64 : Int64.Set.t meet_naked_number_kind
  | Nativeint : Targetint_32_64.Set.t meet_naked_number_kind
  | Vec128 : Vector_types.Vec128.Bit_pattern.Set.t meet_naked_number_kind
  | Vec256 : Vector_types.Vec256.Bit_pattern.Set.t meet_naked_number_kind
  | Vec512 : Vector_types.Vec512.Bit_pattern.Set.t meet_naked_number_kind
  | Mask : Vector_types.Mask.Bit_pattern.Set.t meet_naked_number_kind

let[@inline] meet_naked_number (type a) (kind : a meet_naked_number_kind) env t
    : a meet_shortcut =
  let head_to_proof (head : _ Or_unknown_or_bottom.t) coercion ~is_empty :
      _ meet_shortcut =
    match head with
    | Ok set ->
      let set = coercion set in
      if is_empty set then Invalid else Known_result set
    | Unknown -> Need_meet
    | Bottom -> Invalid
  in
  let wrong_kind () =
    let kind_string =
      match kind with
      | Float32 -> "Naked_float32"
      | Float -> "Naked_float"
      | Int8 -> "Naked_int8"
      | Int16 -> "Naked_int16"
      | Int32 -> "Naked_int32"
      | Int64 -> "Naked_int64"
      | Nativeint -> "Naked_nativeint"
      | Vec128 -> "Naked_vec128"
      | Vec256 -> "Naked_vec256"
      | Vec512 -> "Naked_vec512"
      | Mask -> "Naked_mask"
    in
    wrong_kind kind_string t (Invalid : _ meet_shortcut)
  in
  match expand_head env t with
  | Value _ -> wrong_kind ()
  | Naked_immediate _ -> wrong_kind ()
  | Rec_info _ -> wrong_kind ()
  | Region _ -> wrong_kind ()
  | Naked_mask vs -> (
    match kind with
    | Mask ->
      head_to_proof vs
        (fun (fs : TG.head_of_kind_naked_mask) ->
          (fs :> Vector_types.Mask.Bit_pattern.Set.t))
        ~is_empty:Vector_types.Mask.Bit_pattern.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_float32 fs -> (
    match kind with
    | Float32 ->
      head_to_proof fs
        (fun (fs : TG.head_of_kind_naked_float32) -> (fs :> Float32.Set.t))
        ~is_empty:Float32.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_float fs -> (
    match kind with
    | Float ->
      head_to_proof fs
        (fun (fs : TG.head_of_kind_naked_float) -> (fs :> Float.Set.t))
        ~is_empty:Float.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_int8 is -> (
    match kind with
    | Int8 ->
      head_to_proof is
        (fun (is : TG.head_of_kind_naked_int8) -> (is :> Int8.Set.t))
        ~is_empty:Int8.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_int16 is -> (
    match kind with
    | Int16 ->
      head_to_proof is
        (fun (is : TG.head_of_kind_naked_int16) -> (is :> Int16.Set.t))
        ~is_empty:Int16.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_int32 is -> (
    match kind with
    | Int32 ->
      head_to_proof is
        (fun (is : TG.head_of_kind_naked_int32) -> (is :> Int32.Set.t))
        ~is_empty:Int32.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_int64 is -> (
    match kind with
    | Int64 ->
      head_to_proof is
        (fun (is : TG.head_of_kind_naked_int64) -> (is :> Int64.Set.t))
        ~is_empty:Int64.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_nativeint is -> (
    match kind with
    | Nativeint ->
      head_to_proof is
        (fun (is : TG.head_of_kind_naked_nativeint) ->
          (is :> Targetint_32_64.Set.t))
        ~is_empty:Targetint_32_64.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_vec128 vs -> (
    match kind with
    | Vec128 ->
      head_to_proof vs
        (fun (fs : TG.head_of_kind_naked_vec128) ->
          (fs :> Vector_types.Vec128.Bit_pattern.Set.t))
        ~is_empty:Vector_types.Vec128.Bit_pattern.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_vec256 vs -> (
    match kind with
    | Vec256 ->
      head_to_proof vs
        (fun (fs : TG.head_of_kind_naked_vec256) ->
          (fs :> Vector_types.Vec256.Bit_pattern.Set.t))
        ~is_empty:Vector_types.Vec256.Bit_pattern.Set.is_empty
    | _ -> wrong_kind ())
  | Naked_vec512 vs -> (
    match kind with
    | Vec512 ->
      head_to_proof vs
        (fun (fs : TG.head_of_kind_naked_vec512) ->
          (fs :> Vector_types.Vec512.Bit_pattern.Set.t))
        ~is_empty:Vector_types.Vec512.Bit_pattern.Set.is_empty
    | _ -> wrong_kind ())

let meet_naked_float32s = meet_naked_number Float32

let meet_naked_floats = meet_naked_number Float

let meet_naked_int8s = meet_naked_number Int8

let meet_naked_int16s = meet_naked_number Int16

let meet_naked_int32s = meet_naked_number Int32

let meet_naked_int64s = meet_naked_number Int64

let meet_naked_nativeints = meet_naked_number Nativeint

let meet_naked_vec128s = meet_naked_number Vec128

let meet_naked_vec256s = meet_naked_number Vec256

let meet_naked_vec512s = meet_naked_number Vec512

let meet_naked_masks = meet_naked_number Mask

type variant_like_proof =
  { const_ctors : Target_ocaml_int.Set.t Or_unknown.t;
    non_const_ctors_with_sizes :
      (Target_ocaml_int.t * K.Block_shape.t) Tag.Scannable.Map.t
  }

let prove_variant_like_generic_value env
    (value_head : TG.head_of_kind_value_non_null) :
    variant_like_proof generic_proof =
  match value_head with
  | Variant blocks_imms -> (
    match blocks_imms.blocks with
    | Unknown -> Unknown
    | Known blocks -> (
      match
        TG.Row_like_for_blocks.all_tags_and_sizes
          ~machine_width:(TE.machine_width env) blocks
      with
      | Unknown -> Unknown
      | Known non_const_ctors_with_sizes -> (
        let non_const_ctors_with_sizes =
          (* CR pchambart: we could ignore non-scannable tags for the meet_
             version *)
          Tag.Map.fold
            (fun tag size (result : _ Or_unknown.t) : _ Or_unknown.t ->
              match result with
              | Unknown -> Unknown
              | Known result -> (
                match Tag.Scannable.of_tag tag with
                | None -> Unknown
                | Some tag -> Known (Tag.Scannable.Map.add tag size result)))
            non_const_ctors_with_sizes
            (Or_unknown.Known Tag.Scannable.Map.empty)
        in
        match non_const_ctors_with_sizes with
        | Unknown -> Unknown
        | Known non_const_ctors_with_sizes ->
          let const_ctors : _ Or_unknown.t =
            match blocks_imms.immediates with
            | Unknown -> Unknown
            | Known imms -> (
              match prove_naked_immediates_generic env imms with
              | Unknown -> Unknown
              | Invalid -> Known Target_ocaml_int.Set.empty
              | Proved const_ctors -> Known const_ctors)
          in
          Proved { const_ctors; non_const_ctors_with_sizes })))
  | Mutable_block _ -> Unknown
  | Array _ -> Unknown (* We could return Invalid in a strict mode *)
  | Closures _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _
  | Boxed_nativeint _ | String _ ->
    Invalid

let meet_variant_like env t =
  gen_value_to_meet prove_variant_like_generic_value env t

let prove_variant_like env t =
  gen_value_to_proof prove_variant_like_generic_value env t

type boxed_or_tagged_number =
  | Boxed of
      Alloc_mode.For_types.t * Flambda_kind.Boxable_number.t * Type_grammar.t
  | Tagged_immediate

let prove_is_a_boxed_or_tagged_number_value _env
    (value_head : TG.head_of_kind_value_non_null) :
    boxed_or_tagged_number generic_proof =
  match value_head with
  | Variant
      { blocks;
        immediates = _;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    match blocks with
    | Unknown -> Unknown
    | Known blocks ->
      if TG.Row_like_for_blocks.is_bottom blocks
      then Proved Tagged_immediate
      else Unknown)
  | Boxed_float (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_float, contents_ty))
  | Boxed_float32 (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_float32, contents_ty))
  | Boxed_int32 (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_int32, contents_ty))
  | Boxed_int64 (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_int64, contents_ty))
  | Boxed_nativeint (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_nativeint, contents_ty))
  | Boxed_vec128 (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_vec128, contents_ty))
  | Boxed_vec256 (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_vec256, contents_ty))
  | Boxed_vec512 (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_vec512, contents_ty))
  | Boxed_mask (contents_ty, alloc_mode) ->
    Proved (Boxed (alloc_mode, Naked_mask, contents_ty))
  | Mutable_block _ | Closures _ | String _ | Array _ -> Unknown

let prove_nothing _env _ : _ proof_of_property = Unknown

let prove_is_a_boxed_or_tagged_number env t =
  gen_value_to_proof prove_is_a_boxed_or_tagged_number_value env t

let prove_is_a_tagged_immediate env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved Tagged_immediate -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_float32 env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_float32, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_float env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_float, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_or_is_not_a_boxed_float_value _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with Boxed_float _ -> Proved true | _ -> Proved false

let prove_is_or_is_not_a_boxed_float env t =
  gen_value_to_proof prove_is_or_is_not_a_boxed_float_value env t

let prove_is_a_boxed_int32 env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_int32, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_int64 env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_int64, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_nativeint env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_nativeint, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_vec128 env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_vec128, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_vec256 env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_vec256, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_vec512 env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_vec512, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_is_a_boxed_mask env t : _ proof_of_property =
  match prove_is_a_boxed_or_tagged_number env t with
  | Proved (Boxed (_, Naked_mask, _)) -> Proved ()
  | Proved _ -> Unknown
  | Unknown -> Unknown

let prove_unique_tag_and_size_value env
    (value_head : TG.head_of_kind_value_non_null) :
    (Tag.t
    * K.Block_shape.t
    * Target_ocaml_int.t
    * TG.Product.Int_indexed.t
    * Alloc_mode.For_types.t)
    generic_proof =
  match value_head with
  | Variant blocks_imms -> (
    match blocks_imms.immediates with
    | Unknown -> Unknown
    | Known immediates ->
      if is_bottom env immediates
      then
        match blocks_imms.blocks with
        | Unknown -> Unknown
        | Known blocks -> (
          match TG.Row_like_for_blocks.get_singleton blocks with
          | None -> Unknown
          | Some (tag, shape, size, product, alloc_mode) ->
            Proved (tag, shape, size, product, alloc_mode))
      else Unknown)
  | Mutable_block _ | Array _ | Closures _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _
  | Boxed_vec512 _ | Boxed_mask _ | Boxed_nativeint _ | String _ ->
    Unknown

let prove_unique_tag_and_size env t :
    (Tag.t * K.Block_shape.t * Target_ocaml_int.t) proof_of_property =
  match gen_value_to_proof prove_unique_tag_and_size_value env t with
  | Proved (tag, shape, size, _, _) -> Proved (tag, shape, size)
  | Unknown -> Unknown

let prove_unique_fully_constructed_immutable_heap_block env t :
    _ proof_of_property =
  match gen_value_to_proof prove_unique_tag_and_size_value env t with
  | Unknown | Proved (_, _, _, _, (Heap_or_local | Local)) -> Unknown
  | Proved (tag, shape, size, product, Heap) -> (
    let result =
      List.fold_left
        (fun (result : _ proof_of_property) field_ty : _ proof_of_property ->
          match result with
          | Unknown -> result
          | Proved simples_rev -> (
            match TG.get_alias_exn field_ty with
            | exception Not_found -> Unknown
            | simple -> Proved (simple :: simples_rev)))
        (Proved [] : _ proof_of_property)
        (TG.Product.Int_indexed.components product)
    in
    match result with
    | Unknown -> Unknown
    | Proved simples -> Proved (tag, shape, size, List.rev simples))

(* Note: we do not implement this in terms of [meet_is_naked_number_array]
   (below), as the semantics is slightly different. *)
let meet_is_flat_float_array_value _env
    (value_head : TG.head_of_kind_value_non_null) : bool generic_proof =
  match value_head with
  | Array { element_kind = Unknown; _ } -> Unknown
  | Array { element_kind = Bottom; _ } ->
    (* Empty array case. We cannot return Invalid, but any other result is
       correct. We arbitrarily pick [false], as this is what we would get if we
       looked at the tag at runtime. *)
    Proved false
  | Array { element_kind = Ok element_kind; _ } -> (
    match K.With_subkind.kind element_kind with
    | Value -> Proved false
    | Naked_number Naked_float -> Proved true
    | Naked_number _ -> Invalid
    | Region | Rec_info ->
      Misc.fatal_errorf "Wrong element kind for array: %a" K.With_subkind.print
        element_kind)
  | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Closures _ | String _ ->
    Invalid
  | Variant _ | Mutable_block _ ->
    (* In case of untyped code using array primitives on regular blocks *)
    Unknown

let meet_is_flat_float_array env t =
  gen_value_to_meet meet_is_flat_float_array_value env t

let meet_is_non_empty_naked_number_array_value naked_number_kind _env
    (value_head : TG.head_of_kind_value_non_null) : unit generic_proof =
  match value_head with
  | Array { element_kind = Unknown; _ } -> Unknown
  | Array { element_kind = Bottom; _ } -> Invalid
  | Array { element_kind = Ok element_kind; _ } -> (
    match K.With_subkind.kind element_kind with
    | Value -> Invalid
    | Naked_number naked_number_kind' ->
      if K.Naked_number_kind.equal naked_number_kind naked_number_kind'
      then Proved ()
      else Invalid
    | Region | Rec_info ->
      Misc.fatal_errorf "Wrong element kind for array: %a" K.With_subkind.print
        element_kind)
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_int64 _ | Boxed_nativeint _ | Boxed_vec128 _
  | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _ ->
    Invalid

let meet_is_non_empty_naked_number_array naked_number_kind env t =
  gen_value_to_meet
    (meet_is_non_empty_naked_number_array_value naked_number_kind)
    env t

let prove_is_immediates_array_value _env
    (value_head : TG.head_of_kind_value_non_null) : unit generic_proof =
  match value_head with
  | Array { element_kind = Unknown; _ } -> Unknown
  | Array { element_kind = Bottom; _ } ->
    (* Empty array case. We cannot return Invalid, but it's correct to state
       that any value contained in this array must be an immediate. *)
    Proved ()
  | Array { element_kind = Ok element_kind; _ } -> (
    match K.With_subkind.non_null_value_subkind element_kind with
    | Tagged_immediate -> Proved ()
    | Anything | Boxed_float | Boxed_float32 | Boxed_int32 | Boxed_int64
    | Boxed_nativeint | Boxed_vec128 | Boxed_vec256 | Boxed_vec512 | Boxed_mask
    | Variant _ | Float_block _ | Float_array | Immediate_array | Value_array
    | Generic_array | Unboxed_float32_array | Untagged_int_array
    | Untagged_int8_array | Untagged_int16_array | Unboxed_int32_array
    | Unboxed_int64_array | Unboxed_nativeint_array | Unboxed_vec128_array
    | Unboxed_vec256_array | Unboxed_vec512_array | Unboxed_mask_array
    | Unboxed_product_array ->
      Unknown)
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_int64 _ | Boxed_nativeint _ | Closures _ | String _ ->
    Unknown

let prove_is_immediates_array env t =
  gen_value_to_proof prove_is_immediates_array_value env t

let prove_single_closures_entry_generic_value _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Closures { by_function_slot; alloc_mode } -> (
    let of_singleton_type ~exact function_slot closures_entry : _ generic_proof
        =
      let function_type =
        TG.Closures_entry.find_function_type closures_entry ~exact function_slot
      in
      match function_type with
      | Bottom -> Invalid
      | Unknown -> Unknown
      | Ok function_type ->
        Proved (function_slot, alloc_mode, closures_entry, function_type)
    in
    match TG.Row_like_for_closures.get_single_tag by_function_slot with
    | No_singleton -> Unknown
    | Exact_closure (function_slot, closures_entry) ->
      of_singleton_type ~exact:true function_slot closures_entry
    | Incomplete_closure (function_slot, closures_entry) ->
      of_singleton_type ~exact:false function_slot closures_entry)
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_int64 _ | Boxed_nativeint _ | String _ | Array _ ->
    Invalid

let meet_single_closures_entry env t =
  gen_value_to_meet prove_single_closures_entry_generic_value env t

let prove_single_closures_entry env t =
  gen_value_to_proof prove_single_closures_entry_generic_value env t

exception Unknown_code_id

let prove_code_ids_generic_value _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Closures { by_function_slot = { known_closures }; alloc_mode = _ } -> (
    match
      Function_slot.Map.fold
        (fun function_slot row_like acc ->
          (* Here we are computing the code ID when we know that the closure has
             exactly the function slot [function_slot] (we only have a closure
             type when we know a finite overapproximation of the function slots;
             otherwise we would have an [Unknown] type).

             We don't need to check the row-like index domain, as that only
             gives us information about the {b other} closures in the set. *)
          match
            Function_slot.Map.find function_slot
              row_like.TG.maps_to.TG.function_types
          with
          | Unknown | (exception Not_found) -> raise_notrace Unknown_code_id
          | Known function_type -> Code_id.Set.add function_type.code_id acc)
        known_closures Code_id.Set.empty
    with
    | exception Unknown_code_id -> Unknown
    | code_ids when Code_id.Set.is_empty code_ids -> Invalid
    | code_ids -> Proved code_ids)
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_int64 _ | Boxed_nativeint _ | String _ | Array _ ->
    Invalid

let meet_code_ids env t = gen_value_to_meet prove_code_ids_generic_value env t

let prove_code_ids env t = gen_value_to_proof prove_code_ids_generic_value env t

let prove_is_immutable_array_generic_value _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Array { element_kind; length = _; contents; alloc_mode } -> (
    match contents with
    | Known (Immutable { fields }) -> Proved (element_kind, fields, alloc_mode)
    | Known Mutable -> Invalid
    | Unknown -> Unknown)
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_int64 _ | Boxed_nativeint _ | String _ | Closures _ ->
    Unknown

let meet_is_immutable_array env t =
  gen_value_to_meet prove_is_immutable_array_generic_value env t

let prove_is_immutable_array env t =
  gen_value_to_proof prove_is_immutable_array_generic_value env t

let prove_strings_value _env (value_head : TG.head_of_kind_value_non_null) :
    String_info.Set.t generic_proof =
  match value_head with
  | String strs -> Proved strs
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Boxed_int64 _ | Boxed_nativeint _ | Array _ | Closures _ ->
    Invalid

let meet_strings env t = gen_value_to_meet prove_strings_value env t

let prove_strings env t = gen_value_to_proof prove_strings_value env t

type proof_kind =
  | Prove
  | Meet

let[@inline always] inspect_tagging_of_simple_value proof_kind ~min_name_mode
    env (value_head : TG.head_of_kind_value_non_null) : Simple.t generic_proof =
  match value_head with
  | Variant
      { immediates;
        blocks;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    let inspect_immediates () =
      match immediates with
      | Unknown -> Unknown
      | Known t -> (
        let from_alias =
          match
            TE.get_canonical_simple_exn env ~min_name_mode (TG.get_alias_exn t)
          with
          | simple -> Some simple
          | exception Not_found -> None
        in
        match from_alias with
        | Some simple -> Proved simple
        | None -> (
          match meet_naked_immediates env t with
          | Need_meet -> Unknown
          | Invalid -> Invalid
          | Known_result imms -> (
            match Target_ocaml_int.Set.get_singleton imms with
            | Some imm ->
              Proved (Simple.const (Reg_width_const.naked_immediate imm))
            | None -> Unknown)))
    in
    match proof_kind, blocks with
    | Prove, Unknown -> Unknown
    | Prove, Known blocks ->
      if TG.Row_like_for_blocks.is_bottom blocks
      then inspect_immediates ()
      else Unknown
    | Meet, _ -> inspect_immediates ())
  | Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_int64 _
  | Boxed_mask _ | Boxed_nativeint _ | String _ | Array _ | Closures _ ->
    Unknown

let prove_tagging_of_simple env ~min_name_mode t =
  gen_value_to_proof
    (inspect_tagging_of_simple_value Prove ~min_name_mode)
    env t

let meet_tagging_of_simple env ~min_name_mode t =
  gen_value_to_meet (inspect_tagging_of_simple_value Meet ~min_name_mode) env t

let[@inline always] meet_boxed_number_containing_simple
    ~contents_of_boxed_number env ~min_name_mode t : Simple.t meet_shortcut =
  match expand_head env t with
  | Value (Ok { is_null = _; non_null = Ok ty_value }) -> (
    match contents_of_boxed_number ty_value with
    | None -> Invalid
    | Some ty -> (
      match
        TE.get_canonical_simple_exn env ~min_name_mode (TG.get_alias_exn ty)
      with
      | simple -> Known_result simple
      | exception Not_found -> Need_meet))
  | Value (Ok { is_null = _; non_null = Unknown }) | Value Unknown -> Need_meet
  | Value (Ok { is_null = _; non_null = Bottom }) | Value Bottom -> Invalid
  | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
  | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_vec128 _
  | Naked_vec256 _ | Naked_vec512 _ | Naked_nativeint _ | Naked_mask _
  | Rec_info _ | Region _ ->
    wrong_kind "Value" t (Invalid : _ meet_shortcut)

let meet_boxed_float32_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_float32 (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_int32 _
      | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
      | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_float_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_float (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_int32 _
      | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
      | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_int32_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_int32 (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
      | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_int64_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_int64 (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
      | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_nativeint_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_nativeint (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int32 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
      | Boxed_mask _ | Boxed_int64 _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_vec128_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_vec128 (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec256 _
      | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_vec256_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_vec256 (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec128 _
      | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_vec512_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_vec512 (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec128 _
      | Boxed_vec256 _ | Boxed_mask _ | Closures _ | String _ | Array _ ->
        None)

let meet_boxed_mask_containing_simple =
  meet_boxed_number_containing_simple
    ~contents_of_boxed_number:(fun
        (ty_value : TG.head_of_kind_value_non_null) ->
      match ty_value with
      | Boxed_mask (ty, _) -> Some ty
      | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
      | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec128 _
      | Boxed_vec256 _ | Boxed_vec512 _ | Closures _ | String _ | Array _ ->
        None)

let meet_block_field_simple_value ~min_name_mode ~field_kind field_index env
    (value_head : TG.head_of_kind_value_non_null) : Simple.t generic_proof =
  match value_head with
  | Variant
      { immediates = _;
        blocks;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    match blocks with
    | Unknown -> Unknown
    | Known blocks -> (
      if TG.Row_like_for_blocks.is_bottom blocks
      then Invalid
      else
        match
          (TG.Row_like_for_blocks.get_field blocks field_index
            : _ Or_unknown_or_bottom.t)
        with
        | Bottom -> Invalid
        | Unknown -> Unknown
        | Ok ty -> (
          if
            (* It's more straightforward to check the kind of [ty] instead of
               examining the row-like structure directly. *)
            not (Flambda_kind.equal (TG.kind ty) field_kind)
          then Invalid
          else
            match TG.get_alias_exn ty with
            | simple -> (
              match TE.get_canonical_simple_exn env ~min_name_mode simple with
              | simple -> Proved simple
              | exception Not_found -> Unknown)
            | exception Not_found -> Unknown)))
  | Mutable_block _ -> Unknown
  | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_nativeint _
  | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ | Closures _ | String _ | Array _ ->
    Invalid

let meet_block_field_simple env ~min_name_mode ~field_kind t field_index =
  gen_value_to_meet
    (meet_block_field_simple_value ~min_name_mode ~field_kind field_index)
    env t

let meet_project_function_slot_simple_value ~min_name_mode function_slot env
    (value_head : TG.head_of_kind_value_non_null) : Simple.t generic_proof =
  match value_head with
  | Closures { by_function_slot; alloc_mode = _ } -> (
    match
      TG.Row_like_for_closures.get_closure by_function_slot function_slot
    with
    | Unknown -> Unknown
    | Known ty -> (
      match TG.get_alias_exn ty with
      | simple -> (
        match TE.get_canonical_simple_exn env ~min_name_mode simple with
        | simple -> Proved simple
        | exception Not_found -> Unknown)
      | exception Not_found -> Unknown))
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec128 _
  | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ | String _ | Array _ ->
    Invalid

let meet_project_function_slot_simple env ~min_name_mode t function_slot =
  gen_value_to_meet
    (meet_project_function_slot_simple_value ~min_name_mode function_slot)
    env t

let meet_project_value_slot_simple_value ~min_name_mode value_slot env
    (value_head : TG.head_of_kind_value_non_null) : Simple.t generic_proof =
  match value_head with
  | Closures { by_function_slot; alloc_mode = _ } -> (
    match TG.Row_like_for_closures.get_env_var by_function_slot value_slot with
    | Unknown -> Unknown
    | Known ty -> (
      if
        (* It's more straightforward to check the kind of [ty] instead of
           examining the row-like structure directly. *)
        not (Flambda_kind.equal (TG.kind ty) (Value_slot.kind value_slot))
      then Invalid
      else
        match TG.get_alias_exn ty with
        | simple -> (
          match TE.get_canonical_simple_exn env ~min_name_mode simple with
          | simple -> Proved simple
          | exception Not_found -> Unknown)
        | exception Not_found -> Unknown))
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec128 _
  | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ | String _ | Array _ ->
    Invalid

let meet_project_value_slot_simple env ~min_name_mode t value_slot =
  gen_value_to_meet
    (meet_project_value_slot_simple_value ~min_name_mode value_slot)
    env t

let meet_rec_info env t : Rec_info_expr.t meet_shortcut =
  match expand_head env t with
  | Rec_info (Ok rec_info_expr) -> Known_result rec_info_expr
  | Rec_info Unknown -> (
    (* [Rec_info_expr.Var] gets converted into an [Equals] type and tracked in
       the aliases structure in [TG.this_rec_info]; we convert it back to a
       (canonical) [Rec_info_expr.Var] here. *)
    match TG.get_alias_exn t with
    | exception Not_found -> Need_meet
    | simple ->
      let simple = TE.get_canonical_simple_ignoring_name_mode env simple in
      Simple.pattern_match' simple
        ~const:(fun _ -> Misc.fatal_error "Depth variable cannot be a constant")
        ~symbol:(fun _ ~coercion:_ ->
          Misc.fatal_error "Depth variable cannot be a symbol (of kind value)")
        ~var:(fun var ~coercion ->
          if not (Coercion.is_id coercion)
          then Misc.fatal_error "Non-identity coercion on depth variable";
          Known_result (Rec_info_expr.var var)))
  | Rec_info Bottom -> Invalid
  | Value _ | Naked_immediate _ | Naked_float _ | Naked_int8 _ | Naked_int16 _
  | Naked_float32 _ | Naked_int32 _ | Naked_int64 _ | Naked_vec128 _
  | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Naked_nativeint _
  | Region _ ->
    wrong_kind "Rec_info" t (Invalid : _ meet_shortcut)

let prove_alloc_mode_of_boxed_number_value _env
    (value_head : TG.head_of_kind_value_non_null) :
    Alloc_mode.For_types.t generic_proof =
  match value_head with
  | Boxed_float32 (_, alloc_mode)
  | Boxed_float (_, alloc_mode)
  | Boxed_int32 (_, alloc_mode)
  | Boxed_int64 (_, alloc_mode)
  | Boxed_nativeint (_, alloc_mode)
  | Boxed_vec128 (_, alloc_mode)
  | Boxed_vec256 (_, alloc_mode)
  | Boxed_vec512 (_, alloc_mode)
  | Boxed_mask (_, alloc_mode) ->
    Proved alloc_mode
  | Variant _ | Mutable_block _ | String _ | Array _ | Closures _ -> Unknown

let prove_alloc_mode_of_boxed_number env t =
  gen_value_to_proof prove_alloc_mode_of_boxed_number_value env t

let never_holds_locally_allocated_values env var : _ proof_of_property =
  let ty = TE.find env (Name.var var) None in
  match expand_head env ty with
  | Value (Ok { non_null = Unknown | Bottom; _ }) | Value (Unknown | Bottom) ->
    Unknown
  | Value (Ok { non_null = Ok value_head; _ }) -> (
    match value_head with
    | Variant { blocks; _ } -> (
      match blocks with
      | Unknown -> Unknown
      | Known blocks -> (
        if TG.Row_like_for_blocks.is_bottom blocks
        then Proved ()
        else
          match blocks.alloc_mode with
          | Heap -> Proved ()
          | Local | Heap_or_local -> Unknown))
    | Boxed_float32 (_, alloc_mode)
    | Boxed_float (_, alloc_mode)
    | Boxed_int32 (_, alloc_mode)
    | Boxed_int64 (_, alloc_mode)
    | Boxed_nativeint (_, alloc_mode)
    | Boxed_vec128 (_, alloc_mode)
    | Boxed_vec256 (_, alloc_mode)
    | Boxed_vec512 (_, alloc_mode)
    | Boxed_mask (_, alloc_mode)
    | Mutable_block { alloc_mode }
    | Closures { alloc_mode; _ }
    | Array { alloc_mode; _ } -> (
      match alloc_mode with
      | Heap -> Proved ()
      | Local | Heap_or_local -> Unknown)
    | String _ -> Proved ())
  | Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
  | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_vec128 _
  | Naked_vec256 _ | Naked_vec512 _ | Naked_nativeint _ | Naked_mask _
  | Rec_info _ | Region _ ->
    Proved ()

let prove_physical_equality env t1 t2 =
  let incompatible_naked_numbers t1 t2 =
    match expand_head env t1, expand_head env t2 with
    | Naked_float32 (Ok s1), Naked_float32 (Ok s2) ->
      let module FS = Numeric_types.Float32_by_bit_pattern.Set in
      FS.is_empty (FS.inter (s1 :> FS.t) (s2 :> FS.t))
    | Naked_float (Ok s1), Naked_float (Ok s2) ->
      let module FS = Numeric_types.Float_by_bit_pattern.Set in
      FS.is_empty (FS.inter (s1 :> FS.t) (s2 :> FS.t))
    | Naked_int8 (Ok s1), Naked_int8 (Ok s2) ->
      let module IS = Numeric_types.Int8.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_int16 (Ok s1), Naked_int16 (Ok s2) ->
      let module IS = Numeric_types.Int16.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_int32 (Ok s1), Naked_int32 (Ok s2) ->
      let module IS = Numeric_types.Int32.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_int64 (Ok s1), Naked_int64 (Ok s2) ->
      let module IS = Numeric_types.Int64.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_nativeint (Ok s1), Naked_nativeint (Ok s2) ->
      let module IS = Targetint_32_64.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_vec128 (Ok s1), Naked_vec128 (Ok s2) ->
      let module IS = Vector_types.Vec128.Bit_pattern.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_vec256 (Ok s1), Naked_vec256 (Ok s2) ->
      let module IS = Vector_types.Vec256.Bit_pattern.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_vec512 (Ok s1), Naked_vec512 (Ok s2) ->
      let module IS = Vector_types.Vec512.Bit_pattern.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | Naked_mask (Ok s1), Naked_mask (Ok s2) ->
      let module IS = Vector_types.Mask.Bit_pattern.Set in
      IS.is_empty (IS.inter (s1 :> IS.t) (s2 :> IS.t))
    | ( ( Naked_float _ | Naked_float32 _ | Naked_int8 _ | Naked_int16 _
        | Naked_int32 _ | Naked_int64 _ | Naked_nativeint _ | Naked_vec128 _
        | Naked_vec256 _ | Naked_vec512 _ | Naked_mask _ | Value _
        | Naked_immediate _ | Region _ | Rec_info _ ),
        _ ) ->
      false
  in
  let check_heads () : _ proof_of_property =
    match expand_head env t1, expand_head env t2 with
    | ( ( Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
        | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_vec128 _
        | Naked_vec256 _ | Naked_vec512 _ | Naked_nativeint _ | Naked_mask _
        | Rec_info _ | Region _ ),
        _ ) ->
      wrong_kind "Value" t1 (Unknown : _ proof_of_property)
    | ( _,
        ( Naked_immediate _ | Naked_float _ | Naked_float32 _ | Naked_int8 _
        | Naked_int16 _ | Naked_int32 _ | Naked_int64 _ | Naked_vec128 _
        | Naked_vec256 _ | Naked_vec512 _ | Naked_nativeint _ | Naked_mask _
        | Rec_info _ | Region _ ) ) ->
      wrong_kind "Value" t2 (Unknown : _ proof_of_property)
    | Value (Unknown | Bottom), _ | _, Value (Unknown | Bottom) -> Unknown
    | Value (Ok head1), Value (Ok head2) -> (
      match head1, head2 with
      | ( { is_null = Maybe_null _; non_null = Bottom },
          { is_null = Maybe_null _; non_null = Bottom } ) ->
        (* Null is physically equal to Null *)
        Proved true
      | { is_null = Maybe_null _; _ }, _ | _, { is_null = Maybe_null _; _ } ->
        Unknown
      | { is_null = Not_null; non_null = Unknown | Bottom }, _
      | _, { is_null = Not_null; non_null = Unknown | Bottom } ->
        Unknown
      | ( { is_null = Not_null; non_null = Ok head1 },
          { is_null = Not_null; non_null = Ok head2 } ) -> (
        match head1, head2 with
        (* Basic cases:
         * similar heads -> Unknown
         * incompatible contents -> Proved false
         *)
        | Boxed_float (t1, _), Boxed_float (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_float32 (t1, _), Boxed_float32 (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_int32 (t1, _), Boxed_int32 (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_int64 (t1, _), Boxed_int64 (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_nativeint (t1, _), Boxed_nativeint (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_vec128 (t1, _), Boxed_vec128 (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_vec256 (t1, _), Boxed_vec256 (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_vec512 (t1, _), Boxed_vec512 (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Boxed_mask (t1, _), Boxed_mask (t2, _) ->
          if incompatible_naked_numbers t1 t2 then Proved false else Unknown
        | Closures _, Closures _ -> Unknown
        | String s1, String s2 ->
          let module SS = String_info.Set in
          if SS.is_empty (SS.inter s1 s2) then Proved false else Unknown
        (* Immediates and allocated values -> Proved false *)
        | ( Variant
              { immediates = _;
                blocks = Known blocks;
                extensions = _;
                is_unique = _;
                is_int = _;
                get_tag = _
              },
            ( Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
            | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
            | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _
              ) )
        | ( ( Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
            | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
            | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _
              ),
            Variant
              { immediates = _;
                blocks = Known blocks;
                extensions = _;
                is_unique = _;
                is_int = _;
                get_tag = _
              } )
          when TG.Row_like_for_blocks.is_bottom blocks ->
          Proved false
        (* Variants:
         * incompatible immediates and incompatible block tags -> Proved false
         * same immediate on both sides, no blocks -> Proved true
         *)
        | ( Variant
              { immediates = immediates1;
                blocks = blocks1;
                extensions = _;
                is_unique = _;
                is_int = _;
                get_tag = _
              },
            Variant
              { immediates = immediates2;
                blocks = blocks2;
                extensions = _;
                is_unique = _;
                is_int = _;
                get_tag = _
              } ) -> (
          match immediates1, immediates2, blocks1, blocks2 with
          | Known imms, _, _, Known blocks
            when TG.is_obviously_bottom imms
                 && TG.Row_like_for_blocks.is_bottom blocks ->
            Proved false
          | _, Known imms, Known blocks, _
            when TG.is_obviously_bottom imms
                 && TG.Row_like_for_blocks.is_bottom blocks ->
            Proved false
          | Known imms1, Known imms2, Known blocks1, Known blocks2 -> (
            let immediates_equality : _ generic_proof =
              (* Note: the proof we're returning here has slightly unusual
                 semantics. [Invalid] is only returned if neither input can be
                 an immediate. [Proved false] means that the inputs cannot be
                 both immediates and equal. [Proved true] means that *if* both
                 inputs are immediates, then they are equal.

                 This is what allows us to combine correctly with the property
                 on blocks to return a precise enough result. *)
              match
                ( prove_naked_immediates_generic env imms1,
                  prove_naked_immediates_generic env imms2 )
              with
              | Invalid, Invalid -> Invalid
              | Invalid, _ | _, Invalid -> Proved false
              | Unknown, _ | _, Unknown -> Unknown
              | Proved imms1, Proved imms2 -> (
                let module S = Target_ocaml_int.Set in
                if S.is_empty (S.inter imms1 imms2)
                then Proved false
                else
                  match S.get_singleton imms1, S.get_singleton imms2 with
                  | None, _ | _, None -> Unknown
                  | Some imm1, Some imm2 ->
                    (* We've ruled out the empty intersection case, so the
                       numbers have to be equal *)
                    assert (Target_ocaml_int.equal imm1 imm2);
                    Proved true)
            in
            let blocks_equality : _ generic_proof =
              (* Same semantics as in the immediates case *)
              let is_bottom1 = TG.Row_like_for_blocks.is_bottom blocks1 in
              let is_bottom2 = TG.Row_like_for_blocks.is_bottom blocks2 in
              if is_bottom1 && is_bottom2
              then Invalid
              else if is_bottom1 || is_bottom2
              then Proved false
              else
                match
                  ( TG.Row_like_for_blocks.get_singleton blocks1,
                    TG.Row_like_for_blocks.get_singleton blocks2 )
                with
                | None, _ | _, None -> Unknown
                | ( Some (tag1, shape1, size1, _fields1, _alloc_mode1),
                    Some (tag2, shape2, size2, _fields2, _alloc_mode2) ) ->
                  if
                    Tag.equal tag1 tag2
                    && Target_ocaml_int.equal size1 size2
                    && K.Block_shape.equal shape1 shape2
                  then
                    (* CR vlaviron and chambart: We could add a special case for
                       extension constructors, to try to remove dead branches in
                       try...with handlers *)
                    Unknown
                  else
                    (* Different tags, shapes or sizes: the blocks can't be
                       physically equal. *)
                    Proved false
            in
            (* Note: the [Proved true, Proved true] case cannot be converted to
               [Proved true] (see comment above on semantics) *)
            match immediates_equality, blocks_equality with
            | Proved b, Invalid | Invalid, Proved b -> Proved b
            | Proved false, Proved false -> Proved false
            | _, _ -> Unknown)
          | _, _, _, _ -> Unknown)
        (* Boxed numbers with non-numbers or different kinds -> Proved *)
        | ( Boxed_float _,
            ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_int32 _
            | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
            | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _
              ) )
        | ( ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_int32 _
            | Boxed_int64 _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
            | Boxed_mask _ | Boxed_nativeint _ | Closures _ | String _ | Array _
              ),
            Boxed_float _ )
        | ( Boxed_int32 _,
            ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_int64 _
            | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _
            | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _ | Array _ )
          )
        | ( ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_int64 _
            | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _
            | Boxed_vec512 _ | Boxed_mask _ | Closures _ | String _ | Array _ ),
            Boxed_int32 _ )
        | ( Boxed_int64 _,
            ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_nativeint _
            | Closures _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
            | Boxed_mask _ | String _ | Array _ ) )
        | ( ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_nativeint _
            | Closures _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
            | Boxed_mask _ | String _ | Array _ ),
            Boxed_int64 _ )
        | ( Boxed_vec128 _,
            ( Boxed_vec256 _ | Boxed_vec512 _ | Variant _ | Mutable_block _
            | Boxed_float32 _ | Boxed_nativeint _ | Boxed_mask _ | Closures _
            | String _ | Array _ ) )
        | ( ( Boxed_vec256 _ | Boxed_vec512 _ | Variant _ | Mutable_block _
            | Boxed_float32 _ | Boxed_nativeint _ | Boxed_mask _ | Closures _
            | String _ | Array _ ),
            Boxed_vec128 _ )
        | ( Boxed_vec256 _,
            ( Boxed_vec512 _ | Variant _ | Mutable_block _ | Boxed_float32 _
            | Boxed_nativeint _ | Boxed_mask _ | Closures _ | String _ | Array _
              ) )
        | ( ( Boxed_vec512 _ | Variant _ | Mutable_block _ | Boxed_float32 _
            | Boxed_nativeint _ | Boxed_mask _ | Closures _ | String _ | Array _
              ),
            Boxed_vec256 _ )
        | ( Boxed_vec512 _,
            ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_nativeint _
            | Boxed_mask _ | Closures _ | String _ | Array _ ) )
        | ( ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_nativeint _
            | Boxed_mask _ | Closures _ | String _ | Array _ ),
            Boxed_vec512 _ )
        | ( Boxed_mask _,
            ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_nativeint _
            | Closures _ | String _ | Array _ ) )
        | ( ( Variant _ | Mutable_block _ | Boxed_float32 _ | Boxed_nativeint _
            | Closures _ | String _ | Array _ ),
            Boxed_mask _ )
        | ( Boxed_nativeint _,
            ( Variant _ | Mutable_block _ | Boxed_float32 _ | Closures _
            | String _ | Array _ ) )
        | ( ( Variant _ | Mutable_block _ | Boxed_float32 _ | Closures _
            | String _ | Array _ ),
            Boxed_nativeint _ )
        | ( Boxed_float32 _,
            (Variant _ | Mutable_block _ | Closures _ | String _ | Array _) )
        | ( (Variant _ | Mutable_block _ | Closures _ | String _ | Array _),
            Boxed_float32 _ ) ->
          Proved false
        (* Closures and non-closures -> Proved *)
        | Closures _, (Variant _ | Mutable_block _ | String _ | Array _)
        | (Variant _ | Mutable_block _ | String _ | Array _), Closures _ ->
          Proved false
        (* Strings and non-strings -> Proved *)
        | String _, (Variant _ | Mutable_block _ | Array _)
        | (Variant _ | Mutable_block _ | Array _), String _ ->
          Proved false
        (* Due to various hacks in existing code (including in the compiler), it
           would be dangerous to assume that variants, mutable blocks and arrays
           cannot alias to each other *)
        | ( (Variant _ | Mutable_block _ | Array _),
            (Variant _ | Mutable_block _ | Array _) ) ->
          Unknown))
  in
  match TG.get_alias_opt t1, TG.get_alias_opt t2 with
  | Some s1, Some s2 ->
    let const c1 =
      Simple.pattern_match' s2
        ~const:(fun c2 : _ proof_of_property ->
          if Reg_width_const.equal c1 c2 then Proved true else Proved false)
        ~symbol:(fun _ ~coercion:_ : _ proof_of_property -> Proved false)
        ~var:(fun _ ~coercion:_ -> check_heads ())
    in
    let symbol sym1 ~coercion:_ =
      Simple.pattern_match' s2
        ~const:(fun _ : _ proof_of_property -> Proved false)
        ~symbol:(fun sym2 ~coercion:_ : _ proof_of_property ->
          if Symbol.equal sym1 sym2 then Proved true else Proved false)
        ~var:(fun _ ~coercion:_ -> check_heads ())
    in
    let var var1 ~coercion:_ =
      Simple.pattern_match' s2
        ~const:(fun _ -> check_heads ())
        ~symbol:(fun _ ~coercion:_ -> check_heads ())
        ~var:(fun var2 ~coercion:_ : _ proof_of_property ->
          if Variable.equal var1 var2 then Proved true else check_heads ())
    in
    Simple.pattern_match' s1 ~const ~symbol ~var
  | None, Some _ | Some _, None | None, None -> check_heads ()

let bool_to_target_ocaml_int_proof env (bool_proof : bool proof_of_property) :
    Target_ocaml_int.t proof_of_property =
  match bool_proof with
  | Proved b -> Proved (Target_ocaml_int.bool (TE.machine_width env) b)
  | Unknown -> Unknown

let prove_relation env relation ty : _ proof_of_property =
  match TG.Relation.descr relation with
  | Is_null -> bool_to_target_ocaml_int_proof env (prove_is_null env ty)
  | Is_int -> bool_to_target_ocaml_int_proof env (prove_is_int env ty)
  | Get_tag -> (
    match prove_get_tag env ty with
    | Proved tags -> (
      match Tag.Set.get_singleton tags with
      | None -> Unknown
      | Some tag -> Proved (Tag.to_targetint_31_63 (TE.machine_width env) tag))
    | Unknown -> Unknown)

let prove_is_int_type_generic_value ~variant_only env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  let[@local] const_true () =
    Proved
      (TG.alias_type_of K.naked_immediate
         (Simple.untagged_const_true (TE.machine_width env)))
  in
  let[@local] const_false () =
    Proved
      (TG.alias_type_of K.naked_immediate
         (Simple.untagged_const_false (TE.machine_width env)))
  in
  match value_head with
  | Variant blocks_imms -> (
    let[@local] try_var () =
      match blocks_imms.is_int with
      | None -> Unknown
      | Some var -> Proved (TG.alias_type_of K.naked_immediate (Simple.var var))
    in
    match blocks_imms.blocks, blocks_imms.immediates with
    | Unknown, Unknown -> try_var ()
    | Unknown, Known imms ->
      if is_bottom env imms then const_false () else try_var ()
    | Known blocks, Unknown ->
      if TG.Row_like_for_blocks.is_bottom blocks
      then const_true ()
      else try_var ()
    | Known blocks, Known imms ->
      if TG.Row_like_for_blocks.is_bottom blocks
      then if is_bottom env imms then Invalid else const_true ()
      else if is_bottom env imms
      then const_false ()
      else try_var ())
  | Mutable_block _ -> const_false ()
  | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _
  | Boxed_nativeint _ | Closures _ | String _ | Array _ ->
    if variant_only then Invalid else const_false ()

let prove_is_int_type env t =
  gen_value_to_proof (prove_is_int_type_generic_value ~variant_only:false) env t

let meet_is_int_type env t =
  gen_value_to_meet (prove_is_int_type_generic_value ~variant_only:false) env t

let prove_untag_type_generic_value proof_kind _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Variant
      { immediates;
        blocks;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    let[@local] inspect_immediates () =
      match immediates with Unknown -> Unknown | Known t -> Proved t
    in
    match proof_kind, blocks with
    | Prove, Known blocks when TG.Row_like_for_blocks.is_bottom blocks ->
      inspect_immediates ()
    | Prove, (Known _ | Unknown) ->
      (* CR bclement: Consider checking if [is_int] is an alias to [true], which
         we could sometime know without having performed the reduction, if the
         inverse relation is absent. *)
      Unknown
    | Meet, _ -> inspect_immediates ())
  | Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_int64 _
  | Boxed_mask _ | Boxed_nativeint _ | String _ | Array _ | Closures _ ->
    Invalid

let prove_untag_type env t =
  gen_value_to_proof (prove_untag_type_generic_value Prove) env t

let meet_untag_type env t =
  gen_value_to_meet (prove_untag_type_generic_value Meet) env t

let prove_unbox_number_type_generic_value
    (boxable_number_kind : K.Boxable_number.t) _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match boxable_number_kind, value_head with
  | Naked_float32, Boxed_float32 (ty, _)
  | Naked_float, Boxed_float (ty, _)
  | Naked_int32, Boxed_int32 (ty, _)
  | Naked_int64, Boxed_int64 (ty, _)
  | Naked_nativeint, Boxed_nativeint (ty, _)
  | Naked_vec128, Boxed_vec128 (ty, _)
  | Naked_vec256, Boxed_vec256 (ty, _)
  | Naked_vec512, Boxed_vec512 (ty, _)
  | Naked_mask, Boxed_mask (ty, _) ->
    Proved ty
  | ( _,
      ( Boxed_float32 _ | Boxed_float _ | Boxed_int32 _ | Boxed_int64 _
      | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
      | Boxed_mask _ ) )
  | ( ( Naked_float32 | Naked_float | Naked_int32 | Naked_int64
      | Naked_nativeint | Naked_vec128 | Naked_vec256 | Naked_vec512
      | Naked_mask ),
      (Variant _ | Mutable_block _ | Closures _ | String _ | Array _) ) ->
    Invalid

let prove_unbox_number_type boxable_number_kind env t =
  gen_value_to_proof
    (prove_unbox_number_type_generic_value boxable_number_kind)
    env t

let meet_unbox_number_type boxable_number_kind env t =
  gen_value_to_meet
    (prove_unbox_number_type_generic_value boxable_number_kind)
    env t

let prove_get_tag_type_generic_value proof_kind env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Variant
      { immediates; blocks; extensions = _; is_unique = _; is_int = _; get_tag }
    -> (
    let can_be_block () =
      (* CR bclement: Consider checking if [is_int] is an alias to [false],
         which we could sometime know without having performed the reduction, if
         the inverse relation is absent. *)
      match blocks with
      | Known blocks when TG.Row_like_for_blocks.is_bottom blocks -> false
      | Unknown | Known _ -> true
    in
    let inspect_blocks () =
      (* Careful: can only inspect the blocks if we have proven (through a call
         to [Meet] or from the type) that we are a block. *)
      let[@local] try_var () =
        match get_tag with
        | None -> Unknown
        | Some var ->
          Proved (TG.alias_type_of K.naked_immediate (Simple.var var))
      in
      match blocks with
      | Unknown -> try_var ()
      | Known blocks -> (
        if TG.Row_like_for_blocks.is_bottom blocks
        then Invalid
        else
          match TG.Row_like_for_blocks.get_singleton blocks with
          | None -> try_var ()
          | Some (tag, _, _, _, _) ->
            Proved
              (Simple.untagged_const_int
                 (Tag.to_targetint_31_63 (TE.machine_width env) tag)
              |> TG.alias_type_of K.naked_immediate))
    in
    match proof_kind, immediates with
    | Prove, Known immediates when TG.is_obviously_bottom immediates ->
      inspect_blocks ()
    | Prove, (Unknown | Known _) -> if can_be_block () then Unknown else Invalid
    | Meet, _ -> inspect_blocks ())
  | Mutable_block _ | Closures _ | String _ | Array _ ->
    (* Right kind, but we don't know the tag. *)
    Unknown
  | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _ | Boxed_int64 _
  | Boxed_nativeint _ | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _
  | Boxed_mask _ ->
    (* Wrong kind *)
    Unknown

let prove_get_tag_type env t =
  gen_value_to_proof (prove_get_tag_type_generic_value Prove) env t

let meet_get_tag_type env t =
  gen_value_to_meet (prove_get_tag_type_generic_value Meet) env t

let prove_block_load_type_generic_value proof_kind field kind _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Variant
      { immediates;
        blocks;
        extensions = _;
        is_unique = _;
        is_int = _;
        get_tag = _
      } -> (
    let can_be_block () =
      (* CR bclement: Consider checking if [is_int] is an alias to [false],
         which we could sometime know without having performed the reduction, if
         the inverse relation is absent. *)
      match blocks with
      | Known blocks when TG.Row_like_for_blocks.is_bottom blocks -> false
      | Unknown | Known _ -> true
    in
    let[@local] inspect_blocks () =
      match blocks with
      | Unknown -> Unknown
      | Known blocks -> (
        if TG.Row_like_for_blocks.is_bottom blocks
        then Invalid
        else
          (* CR bclement: switch to a more precise implementation for
             [get_field], which actually makes use of the kind information. *)
          match TG.Row_like_for_blocks.get_field blocks field with
          | Bottom -> Invalid
          | Unknown -> Unknown
          | Ok ty -> if K.equal (TG.kind ty) kind then Proved ty else Invalid)
    in
    match proof_kind, immediates with
    | Prove, Known immediates when TG.is_obviously_bottom immediates ->
      inspect_blocks ()
    | Prove, (Unknown | Known _) -> if can_be_block () then Unknown else Invalid
    | Meet, _ -> inspect_blocks ())
  | Mutable_block _ | Boxed_float _ | Boxed_float32 _ | Boxed_int32 _
  | Boxed_vec128 _ | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_int64 _
  | Boxed_mask _ | Boxed_nativeint _ | String _ | Array _ | Closures _ ->
    (* CR-someday bclement: we could be a bit more precise here, by considering
       the kind of the load. *)
    Unknown

let prove_block_load_type field kind env t =
  gen_value_to_proof
    (prove_block_load_type_generic_value Prove field kind)
    env t

let meet_block_load_type field kind env t =
  gen_value_to_meet (prove_block_load_type_generic_value Meet field kind) env t

let prove_project_value_slot_type_generic_value value_slot _env
    (value_head : TG.head_of_kind_value_non_null) : _ generic_proof =
  match value_head with
  | Closures { by_function_slot; alloc_mode = _ } -> (
    match TG.Row_like_for_closures.get_env_var by_function_slot value_slot with
    | Unknown -> Unknown
    | Known ty -> Proved ty)
  | Variant _ | Mutable_block _ | Boxed_float _ | Boxed_float32 _
  | Boxed_int32 _ | Boxed_nativeint _ | Boxed_int64 _ | Boxed_vec128 _
  | Boxed_vec256 _ | Boxed_vec512 _ | Boxed_mask _ | String _ | Array _ ->
    Invalid

let prove_project_value_slot_type value_slot env t =
  gen_value_to_proof
    (prove_project_value_slot_type_generic_value value_slot)
    env t

let meet_project_value_slot_type value_slot env t =
  gen_value_to_meet
    (prove_project_value_slot_type_generic_value value_slot)
    env t
