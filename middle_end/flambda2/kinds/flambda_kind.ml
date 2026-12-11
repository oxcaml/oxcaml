(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2017--2019 OCamlPro SAS                                    *)
(*   Copyright 2017--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module Mixed_block_lambda_shape = Mixed_block_shape

module Naked_number_kind = struct
  type t =
    | Naked_immediate
    | Naked_float32
    | Naked_float
    | Naked_int8
    | Naked_int16
    | Naked_int32
    | Naked_int64
    | Naked_nativeint
    | Naked_vec128
    | Naked_vec256
    | Naked_vec512
    | Naked_mask

  let print ppf t =
    match t with
    | Naked_immediate -> Format.pp_print_string ppf "Naked_immediate"
    | Naked_float32 -> Format.pp_print_string ppf "Naked_float32"
    | Naked_float -> Format.pp_print_string ppf "Naked_float"
    | Naked_int8 -> Format.pp_print_string ppf "Naked_int8"
    | Naked_int16 -> Format.pp_print_string ppf "Naked_int16"
    | Naked_int32 -> Format.pp_print_string ppf "Naked_int32"
    | Naked_int64 -> Format.pp_print_string ppf "Naked_int64"
    | Naked_nativeint -> Format.pp_print_string ppf "Naked_nativeint"
    | Naked_vec128 -> Format.pp_print_string ppf "Naked_vec128"
    | Naked_vec256 -> Format.pp_print_string ppf "Naked_vec256"
    | Naked_vec512 -> Format.pp_print_string ppf "Naked_vec512"
    | Naked_mask -> Format.pp_print_string ppf "Naked_mask"

  let equal
      (( Naked_immediate | Naked_float32 | Naked_float | Naked_int8
       | Naked_int16 | Naked_int32 | Naked_int64 | Naked_nativeint
       | Naked_vec128 | Naked_vec256 | Naked_vec512 | Naked_mask ) as x) y =
    (* polymorphic equality is valid, simpler, and faster than a huge pattern
       match as long as all of ths constructors are constant *)
    Stdlib.( = ) x y
end

type t =
  | Value
  | Naked_number of Naked_number_kind.t
  | Region
  | Rec_info

type kind = t

let value = Value

let naked_number number_kind = Naked_number number_kind

let naked_immediate = Naked_number Naked_immediate

let naked_float = Naked_number Naked_float

let naked_float32 = Naked_number Naked_float32

let naked_int8 = Naked_number Naked_int8

let naked_int16 = Naked_number Naked_int16

let naked_int32 = Naked_number Naked_int32

let naked_int64 = Naked_number Naked_int64

let naked_nativeint = Naked_number Naked_nativeint

let naked_vec128 = Naked_number Naked_vec128

let naked_vec256 = Naked_number Naked_vec256

let naked_vec512 = Naked_number Naked_vec512

let naked_mask = Naked_number Naked_mask

let region = Region

let rec_info = Rec_info

include Container_types.Make (struct
  type nonrec t = t

  let compare = Stdlib.compare

  let equal t1 t2 = compare t1 t2 = 0

  let hash = Hashtbl.hash

  let print ppf t =
    let colour = Flambda_colours.kind in
    match t with
    | Value ->
      if Flambda_features.unicode ()
      then Format.fprintf ppf "%t@<1>\u{1d54d}%t" colour Flambda_colours.pop
      else Format.fprintf ppf "Val"
    | Naked_number naked_number_kind ->
      if Flambda_features.unicode ()
      then
        match naked_number_kind with
        | Naked_immediate ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d55a}%t" colour
            Flambda_colours.pop
        | Naked_float ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d557}%t" colour
            Flambda_colours.pop
        | Naked_float32 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d557}32%t" colour
            Flambda_colours.pop
        | Naked_int8 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d7e0}%t" colour
            Flambda_colours.pop
        | Naked_int16 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d7d9}@<1>\u{1d7de}%t" colour
            Flambda_colours.pop
        | Naked_int32 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d7db}@<1>\u{1d7da}%t" colour
            Flambda_colours.pop
        | Naked_int64 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d7de}@<1>\u{1d7dc}%t" colour
            Flambda_colours.pop
        | Naked_nativeint ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{2115}%t" colour
            Flambda_colours.pop
        | Naked_vec128 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d54d}128%t" colour
            Flambda_colours.pop
        | Naked_vec256 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d54d}256%t" colour
            Flambda_colours.pop
        | Naked_vec512 ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>\u{1d54d}512%t" colour
            Flambda_colours.pop
        | Naked_mask ->
          Format.fprintf ppf "%t@<1>\u{2115}@<1>mask%t" colour
            Flambda_colours.pop
      else
        Format.fprintf ppf "(Naked_number %a)" Naked_number_kind.print
          naked_number_kind
    | Region ->
      if Flambda_features.unicode ()
      then
        Format.fprintf ppf "%t@<1>\u{211d}@<1>\u{1d558}%t" colour
          Flambda_colours.pop
      else Format.fprintf ppf "Region"
    | Rec_info ->
      if Flambda_features.unicode ()
      then Format.fprintf ppf "%t@<1>\u{211d}%t" colour Flambda_colours.pop
      else Format.fprintf ppf "Rec"
end)

let print_kind = print

let is_value t =
  match t with Value -> true | Naked_number _ | Region | Rec_info -> false

let is_naked_float t =
  match t with
  | Naked_number Naked_float -> true
  | Value
  | Naked_number
      ( Naked_immediate | Naked_float32 | Naked_int8 | Naked_int16 | Naked_int32
      | Naked_int64 | Naked_nativeint | Naked_vec128 | Naked_vec256
      | Naked_vec512 | Naked_mask )
  | Region | Rec_info ->
    false

(* Note that the flat suffix cannot include tagged immediates, since we don't
   have a global view as to whether they might end up being part of a type
   involving boxed values. *)
type flat_suffix_element =
  | Naked_float
  | Naked_float32
  | Naked_int8
  | Naked_int16
  | Naked_int32
  | Naked_int64
  | Naked_nativeint
  | Naked_immediate
  | Naked_vec128
  | Naked_vec256
  | Naked_vec512
  | Naked_mask

module Flat_suffix_element0 = struct
  type t = flat_suffix_element

  let kind t =
    match t with
    | Naked_float -> naked_float
    | Naked_float32 -> naked_float32
    | Naked_int8 -> naked_int8
    | Naked_int16 -> naked_int16
    | Naked_int32 -> naked_int32
    | Naked_int64 -> naked_int64
    | Naked_nativeint -> naked_nativeint
    | Naked_immediate -> naked_immediate
    | Naked_vec128 -> naked_vec128
    | Naked_vec256 -> naked_vec256
    | Naked_vec512 -> naked_vec512
    | Naked_mask -> naked_mask

  let naked_float = Naked_float

  let compare = Stdlib.compare

  let equal = Stdlib.( = )

  let size_in_words = function
    | Naked_float | Naked_float32 | Naked_int8 | Naked_int16 | Naked_int32
    | Naked_int64 | Naked_nativeint | Naked_immediate ->
      1
    | Naked_vec128 -> 2
    | Naked_vec256 -> 4
    | Naked_vec512 -> 8
    | Naked_mask -> 1

  let print ppf t =
    match t with
    | Naked_float -> Format.pp_print_string ppf "Naked_float"
    | Naked_float32 -> Format.pp_print_string ppf "Naked_float32"
    | Naked_int8 -> Format.pp_print_string ppf "Naked_int8"
    | Naked_int16 -> Format.pp_print_string ppf "Naked_int16"
    | Naked_int32 -> Format.pp_print_string ppf "Naked_int32"
    | Naked_int64 -> Format.pp_print_string ppf "Naked_int64"
    | Naked_nativeint -> Format.pp_print_string ppf "Naked_nativeint"
    | Naked_immediate -> Format.pp_print_string ppf "Naked_immediate"
    | Naked_vec128 -> Format.pp_print_string ppf "Naked_vec128"
    | Naked_vec256 -> Format.pp_print_string ppf "Naked_vec256"
    | Naked_vec512 -> Format.pp_print_string ppf "Naked_vec512"
    | Naked_mask -> Format.pp_print_string ppf "Naked_mask"

  let from_singleton_mixed_block_element
      (elt : _ Mixed_block_lambda_shape.Singleton_mixed_block_element.t) =
    match elt with
    | Float_boxed _ | Float64 -> Naked_float
    | Float32 -> Naked_float32
    | Bits8 -> Naked_int8
    | Bits16 -> Naked_int16
    | Bits32 -> Naked_int32
    | Bits64 -> Naked_int64
    | Vec128 -> Naked_vec128
    | Vec256 -> Naked_vec256
    | Vec512 -> Naked_vec512
    | Mask -> Naked_mask
    | Word -> Naked_nativeint
    | Untagged_immediate -> Naked_immediate
    | Value _ ->
      (* CR: consider printing the value kind *)
      Misc.fatal_error
        "Cannot convert [Value] mixed block elements to flat suffix elements"
end

module Mixed_block_shape = struct
  type kind = t

  type t =
    { value_prefix_size : int;
      flat_suffix : Flat_suffix_element0.t array;
      field_kinds : kind array
          (* [field_kinds] is uniquely determined by [flat_suffix]. The kinds
             are the thing used during most of Flambda 2, but the [flat_suffix]
             is required for compilation to Cmm. We could also use a kind with
             subkind, but that would require significant restructuring in this
             file, and would provide an overly-permissive type in the face of
             the various restrictions as to what suffix elements are
             permitted. *)
          (* Note: if we decide to use a kind with subkind, the shapes will
             have to be rewritten in the reaper, see reaper/rebuild.ml. *)
    }

  let value_prefix_size t = t.value_prefix_size

  let flat_suffix t = t.flat_suffix

  let field_kinds t = t.field_kinds

  let size_in_words t =
    Array.fold_left
      (fun acc x -> acc + Flat_suffix_element0.size_in_words x)
      t.value_prefix_size t.flat_suffix

  let offset_in_words t index =
    if index <= t.value_prefix_size
    then index
    else
      let o = ref t.value_prefix_size in
      let flat = index - t.value_prefix_size in
      for i = 0 to flat - 1 do
        o := !o + Flat_suffix_element0.size_in_words t.flat_suffix.(i)
      done;
      !o

  (* This function has two meanings. The first is to say whether two shapes are
     equivalent. The second is to tell whether two shapes are compatible.
     Currently this matches with equivalence, but if we introduce subkinds this
     will have to be split into two functions. *)
  let equal
      { value_prefix_size = value_prefix_size1;
        flat_suffix = flat_suffix1;
        field_kinds = _
      }
      { value_prefix_size = value_prefix_size2;
        flat_suffix = flat_suffix2;
        field_kinds = _
      } =
    Int.equal value_prefix_size1 value_prefix_size2
    && Int.equal (Array.length flat_suffix1) (Array.length flat_suffix2)
    && Array.for_all2 Flat_suffix_element0.equal flat_suffix1 flat_suffix2

  let print ppf t =
    Format.fprintf ppf "@[<hov 1>((fields@ %a)@ (value_prefix_size@ %d))@]"
      (Format.pp_print_list ~pp_sep:Format.pp_print_space
         Flat_suffix_element0.print)
      (Array.to_list t.flat_suffix)
      t.value_prefix_size

  let compare
      { value_prefix_size = value_prefix_size1;
        flat_suffix = flat_suffix1;
        field_kinds = _
      }
      { value_prefix_size = value_prefix_size2;
        flat_suffix = flat_suffix2;
        field_kinds = _
      } =
    let c = Int.compare value_prefix_size1 value_prefix_size2 in
    if c <> 0
    then c
    else
      Misc.Stdlib.Array.compare Flat_suffix_element0.compare flat_suffix1
        flat_suffix2

  let from_prefix_size_and_suffix_elements prefix_size suffix =
    let field_kinds =
      Array.of_list
      @@ List.init prefix_size (fun _ -> Value)
      @ List.map Flat_suffix_element0.kind suffix
    in
    { value_prefix_size = prefix_size;
      flat_suffix = Array.of_list suffix;
      field_kinds
    }
end

module Scannable_block_shape = struct
  type t =
    | Value_only
    | Mixed_record of Mixed_block_shape.t

  (* Some users rely on shapes not being compatible if they're not equal. *)
  let equal t1 t2 =
    match t1, t2 with
    | Value_only, Value_only -> true
    | Mixed_record t1, Mixed_record t2 -> Mixed_block_shape.equal t1 t2
    | (Value_only | Mixed_record _), _ -> false

  let compare t1 t2 =
    match t1, t2 with
    | Value_only, Value_only -> 0
    | Value_only, _ -> -1
    | _, Value_only -> 1
    | Mixed_record kinds1, Mixed_record kinds2 ->
      Mixed_block_shape.compare kinds1 kinds2

  let print ppf t =
    match t with
    | Value_only -> Format.fprintf ppf "Value_only"
    | Mixed_record mixed ->
      Format.fprintf ppf "(Mixed_record@ %a)" Mixed_block_shape.print mixed

  let element_kind t index =
    match t with
    | Value_only -> Value
    | Mixed_record t -> (Mixed_block_shape.field_kinds t).(index)

  let from_mixed_block_shape (shape : _ Mixed_block_lambda_shape.t) : t =
    let lambda_flat_suffix = Mixed_block_lambda_shape.flat_suffix shape in
    if Array.length lambda_flat_suffix = 0
    then Value_only
    else
      let value_prefix_kinds =
        Array.map (fun _ -> value) (Mixed_block_lambda_shape.value_prefix shape)
      in
      let flat_suffix =
        Array.map Flat_suffix_element0.from_singleton_mixed_block_element
          lambda_flat_suffix
      in
      let flat_suffix_kinds = Array.map Flat_suffix_element0.kind flat_suffix in
      Mixed_record
        { flat_suffix;
          value_prefix_size = Array.length value_prefix_kinds;
          field_kinds = Array.concat [value_prefix_kinds; flat_suffix_kinds]
        }
end

module Block_shape = struct
  type t =
    | Scannable of Scannable_block_shape.t
    | Float_record

  let equal t1 t2 =
    match t1, t2 with
    | Scannable shape1, Scannable shape2 ->
      Scannable_block_shape.equal shape1 shape2
    | Float_record, Float_record -> true
    | (Scannable _ | Float_record), _ -> false

  let compare t1 t2 =
    match t1, t2 with
    | Scannable shape1, Scannable shape2 ->
      Scannable_block_shape.compare shape1 shape2
    | Scannable _, Float_record -> -1
    | Float_record, Scannable _ -> 1
    | Float_record, Float_record -> 0

  let print ppf t =
    match t with
    | Scannable shape ->
      Format.fprintf ppf "(Scannable@ %a)" Scannable_block_shape.print shape
    | Float_record -> Format.fprintf ppf "Float_record"

  let element_kind t index =
    match t with
    | Scannable shape -> Scannable_block_shape.element_kind shape index
    | Float_record -> Naked_number Naked_float
end

module Standard_int = struct
  type t =
    | Tagged_immediate
    | Naked_immediate
    | Naked_int8
    | Naked_int16
    | Naked_int32
    | Naked_int64
    | Naked_nativeint

  let to_kind t : kind =
    match t with
    | Tagged_immediate -> Value
    | Naked_immediate -> Naked_number Naked_immediate
    | Naked_int8 -> Naked_number Naked_int8
    | Naked_int16 -> Naked_number Naked_int16
    | Naked_int32 -> Naked_number Naked_int32
    | Naked_int64 -> Naked_number Naked_int64
    | Naked_nativeint -> Naked_number Naked_nativeint

  include Container_types.Make (struct
    type nonrec t = t

    let print ppf t =
      match t with
      | Tagged_immediate -> Format.pp_print_string ppf "Tagged_immediate"
      | Naked_immediate -> Format.pp_print_string ppf "Naked_immediate"
      | Naked_int8 -> Format.pp_print_string ppf "Naked_int8"
      | Naked_int16 -> Format.pp_print_string ppf "Naked_int16"
      | Naked_int32 -> Format.pp_print_string ppf "Naked_int32"
      | Naked_int64 -> Format.pp_print_string ppf "Naked_int64"
      | Naked_nativeint -> Format.pp_print_string ppf "Naked_nativeint"

    let compare = Stdlib.compare

    let equal t1 t2 = compare t1 t2 = 0

    let hash = Hashtbl.hash
  end)

  let print_lowercase ppf t =
    match t with
    | Tagged_immediate -> Format.pp_print_string ppf "tagged_immediate"
    | Naked_immediate -> Format.pp_print_string ppf "naked_immediate"
    | Naked_int8 -> Format.pp_print_string ppf "naked_int8"
    | Naked_int16 -> Format.pp_print_string ppf "naked_int16"
    | Naked_int32 -> Format.pp_print_string ppf "naked_int32"
    | Naked_int64 -> Format.pp_print_string ppf "naked_int64"
    | Naked_nativeint -> Format.pp_print_string ppf "naked_nativeint"
end

module Boxable_number = struct
  type t =
    | Naked_float32
    | Naked_float
    | Naked_int32
    | Naked_int64
    | Naked_nativeint
    | Naked_vec128
    | Naked_vec256
    | Naked_vec512
    | Naked_mask

  let unboxed_kind t : kind =
    match t with
    | Naked_float32 -> Naked_number Naked_float32
    | Naked_float -> Naked_number Naked_float
    | Naked_int32 -> Naked_number Naked_int32
    | Naked_int64 -> Naked_number Naked_int64
    | Naked_nativeint -> Naked_number Naked_nativeint
    | Naked_vec128 -> Naked_number Naked_vec128
    | Naked_vec256 -> Naked_number Naked_vec256
    | Naked_vec512 -> Naked_number Naked_vec512
    | Naked_mask -> Naked_number Naked_mask

  include Container_types.Make (struct
    type nonrec t = t

    let print ppf t =
      match t with
      | Naked_float32 -> Format.pp_print_string ppf "Naked_float32"
      | Naked_float -> Format.pp_print_string ppf "Naked_float"
      | Naked_int32 -> Format.pp_print_string ppf "Naked_int32"
      | Naked_int64 -> Format.pp_print_string ppf "Naked_int64"
      | Naked_nativeint -> Format.pp_print_string ppf "Naked_nativeint"
      | Naked_vec128 -> Format.pp_print_string ppf "Naked_vec128"
      | Naked_vec256 -> Format.pp_print_string ppf "Naked_vec256"
      | Naked_vec512 -> Format.pp_print_string ppf "Naked_vec512"
      | Naked_mask -> Format.pp_print_string ppf "Naked_mask"

    let compare = Stdlib.compare

    let equal t1 t2 = compare t1 t2 = 0

    let hash = Hashtbl.hash
  end)

  let print_lowercase ppf t =
    match t with
    | Naked_float32 -> Format.pp_print_string ppf "naked_float32"
    | Naked_float -> Format.pp_print_string ppf "naked_float"
    | Naked_int32 -> Format.pp_print_string ppf "naked_int32"
    | Naked_int64 -> Format.pp_print_string ppf "naked_int64"
    | Naked_nativeint -> Format.pp_print_string ppf "naked_nativeint"
    | Naked_vec128 -> Format.pp_print_string ppf "naked_vec128"
    | Naked_vec256 -> Format.pp_print_string ppf "naked_vec256"
    | Naked_vec512 -> Format.pp_print_string ppf "naked_vec512"
    | Naked_mask -> Format.pp_print_string ppf "naked_mask"

  let print_lowercase_short ppf t =
    match t with
    | Naked_float32 -> Format.pp_print_string ppf "float32"
    | Naked_float -> Format.pp_print_string ppf "float"
    | Naked_int32 -> Format.pp_print_string ppf "int32"
    | Naked_int64 -> Format.pp_print_string ppf "int64"
    | Naked_nativeint -> Format.pp_print_string ppf "nativeint"
    | Naked_vec128 -> Format.pp_print_string ppf "vec128"
    | Naked_vec256 -> Format.pp_print_string ppf "vec256"
    | Naked_vec512 -> Format.pp_print_string ppf "vec512"
    | Naked_mask -> Format.pp_print_string ppf "mask"
end

module With_subkind = struct
  module Nullable = struct
    type t =
      | Nullable
      | Non_nullable

    include Container_types.Make (struct
      type nonrec t = t

      let print ppf t =
        match t with Nullable -> Format.fprintf ppf "?" | Non_nullable -> ()

      let compare t1 t2 =
        match t1, t2 with
        | Nullable, Nullable | Non_nullable, Non_nullable -> 0
        | Nullable, Non_nullable -> -1
        | Non_nullable, Nullable -> 1

      let equal t1 t2 = compare t1 t2 = 0

      let hash = Hashtbl.hash
    end)
  end

  let any_value_class =
    Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:true
      ~may_be_ooh_block:true ~may_be_heap_block:true

  let any_non_null_value_class =
    Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:false
      ~may_be_ooh_block:true ~may_be_heap_block:true

  let tagged_int_class =
    Scannable.Class.create ~may_be_tagged_int:true ~may_be_null:false
      ~may_be_ooh_block:false ~may_be_heap_block:false

  (* Temporary: the form in which the subkind of a kind is stored. Later changes
     make the code that reads a kind use [value_subkind] instead. Removed by
     "Store the subkind of a Flambda 2 kind as a Scannable.t". *)
  module Stored_subkind = struct
    type t =
      | Anything
      | Boxed_float32
      | Boxed_float
      | Boxed_int32
      | Boxed_int64
      | Boxed_nativeint
      | Boxed_vec128
      | Boxed_vec256
      | Boxed_vec512
      | Boxed_mask
      | Tagged_immediate
      | Gc_ignorable
      | Variant of
          { consts : Target_ocaml_int.Set.t;
            non_consts : constructor_shape Tag.Scannable.Map.t
          }
      | Float_block of { num_fields : int }
      | Float_array
      | Immediate_array
      | Value_array
      | Generic_array
      | Unboxed_float32_array
      | Untagged_int_array
      | Untagged_int8_array
      | Untagged_int16_array
      | Unboxed_int32_array
      | Unboxed_int64_array
      | Unboxed_nativeint_array
      | Unboxed_vec128_array
      | Unboxed_vec256_array
      | Unboxed_vec512_array
      | Unboxed_mask_array
      | Unboxed_product_array

    and constructor_shape =
      | Undetermined
      | Determined of Block_shape.t * full_kind list

    and full_kind =
      { kind : kind;
        value_subkind : t;
        nullable : Nullable.t
      }
  end

  module Non_null_value_subkind = struct
    type t =
      | Boxed_float32
      | Boxed_float
      | Boxed_int32
      | Boxed_int64
      | Boxed_nativeint
      | Boxed_vec128
      | Boxed_vec256
      | Boxed_vec512
      | Boxed_mask
      | Variant of { non_consts : constructor_shape Tag.Scannable.Map.t }
      | Float_block of { num_fields : int }
      | Float_array
      | Immediate_array
      | Value_array
      | Generic_array
      | Unboxed_float32_array
      | Untagged_int_array
      | Untagged_int8_array
      | Untagged_int16_array
      | Unboxed_int32_array
      | Unboxed_int64_array
      | Unboxed_nativeint_array
      | Unboxed_vec128_array
      | Unboxed_vec256_array
      | Unboxed_vec512_array
      | Unboxed_mask_array
      | Unboxed_product_array
    (* CR mshinwell: more information could be added to
       [Unboxed_product_array] *)

    and constructor_shape = Stored_subkind.constructor_shape =
      | Undetermined
      | Determined of Block_shape.t * full_kind list

    and value_subkind = (Target_ocaml_int.Set.t, t option) Scannable.t

    (* CR vlaviron: only [Value] kinds need [value_subkind] and [nullable]
       fields. We should switch this to a variant in the future to avoid
       confusion. *)
    and full_kind = Stored_subkind.full_kind =
      { kind : kind;
        value_subkind : Stored_subkind.t;
        nullable : Nullable.t
      }

    (* Temporary: the subkind that the stored form of a kind stands for. This
       becomes a field access when the subkind itself is stored. Removed by
       "Store the subkind of a Flambda 2 kind as a Scannable.t". *)
    let value_subkind_of_stored
        ({ kind = _; value_subkind; nullable } : full_kind) : value_subkind =
      let null =
        match nullable with Nullable -> true | Non_nullable -> false
      in
      let block (shape : t) : value_subkind =
        { null;
          tagged_ints = No_tagged_ints;
          blocks = Blocks { location = Ooh_or_heap; shape = Some shape }
        }
      in
      match value_subkind with
      | Anything ->
        { null;
          tagged_ints = Any_tagged_int;
          blocks = Blocks { location = Ooh_or_heap; shape = None }
        }
      | Tagged_immediate ->
        { null; tagged_ints = Any_tagged_int; blocks = No_blocks }
      | Gc_ignorable ->
        { null;
          tagged_ints = Any_tagged_int;
          blocks = Blocks { location = Ooh; shape = None }
        }
      | Variant { consts; non_consts } ->
        { null;
          tagged_ints =
            (if Target_ocaml_int.Set.is_empty consts
             then No_tagged_ints
             else Tagged_ints consts);
          blocks =
            (* Only the tags are looked at. A constructor with a field whose
               kind has no value still gives [Blocks]. *)
            (if Tag.Scannable.Map.is_empty non_consts
             then No_blocks
             else
               Blocks
                 { location = Ooh_or_heap;
                   shape = Some (Variant { non_consts })
                 })
        }
      | Float_block { num_fields } -> block (Float_block { num_fields })
      | Boxed_float32 -> block Boxed_float32
      | Boxed_float -> block Boxed_float
      | Boxed_int32 -> block Boxed_int32
      | Boxed_int64 -> block Boxed_int64
      | Boxed_nativeint -> block Boxed_nativeint
      | Boxed_vec128 -> block Boxed_vec128
      | Boxed_vec256 -> block Boxed_vec256
      | Boxed_vec512 -> block Boxed_vec512
      | Boxed_mask -> block Boxed_mask
      | Float_array -> block Float_array
      | Immediate_array -> block Immediate_array
      | Value_array -> block Value_array
      | Generic_array -> block Generic_array
      | Unboxed_float32_array -> block Unboxed_float32_array
      | Untagged_int_array -> block Untagged_int_array
      | Untagged_int8_array -> block Untagged_int8_array
      | Untagged_int16_array -> block Untagged_int16_array
      | Unboxed_int32_array -> block Unboxed_int32_array
      | Unboxed_int64_array -> block Unboxed_int64_array
      | Unboxed_nativeint_array -> block Unboxed_nativeint_array
      | Unboxed_vec128_array -> block Unboxed_vec128_array
      | Unboxed_vec256_array -> block Unboxed_vec256_array
      | Unboxed_vec512_array -> block Unboxed_vec512_array
      | Unboxed_mask_array -> block Unboxed_mask_array
      | Unboxed_product_array -> block Unboxed_product_array

    let rec compatible (t : Stored_subkind.t) ~(when_used_at : Stored_subkind.t)
        =
      match t, when_used_at with
      (* Simple equality cases: *)
      | Anything, Anything
      | Boxed_float, Boxed_float
      | Boxed_float32, Boxed_float32
      | Boxed_int32, Boxed_int32
      | Boxed_int64, Boxed_int64
      | Boxed_nativeint, Boxed_nativeint
      | Boxed_vec128, Boxed_vec128
      | Boxed_vec256, Boxed_vec256
      | Boxed_vec512, Boxed_vec512
      | Boxed_mask, Boxed_mask
      | Tagged_immediate, Tagged_immediate
      | Gc_ignorable, Gc_ignorable
      | Float_array, Float_array
      | Immediate_array, Immediate_array
      | Value_array, Value_array
      | Generic_array, Generic_array
      | Unboxed_float32_array, Unboxed_float32_array
      | Untagged_int_array, Untagged_int_array
      | Untagged_int8_array, Untagged_int8_array
      | Untagged_int16_array, Untagged_int16_array
      | Unboxed_int32_array, Unboxed_int32_array
      | Unboxed_int64_array, Unboxed_int64_array
      | Unboxed_nativeint_array, Unboxed_nativeint_array
      | Unboxed_vec128_array, Unboxed_vec128_array
      | Unboxed_vec256_array, Unboxed_vec256_array
      | Unboxed_vec512_array, Unboxed_vec512_array
      | Unboxed_mask_array, Unboxed_mask_array
      | Unboxed_product_array, Unboxed_product_array ->
        true
      | ( Variant { consts = consts1; non_consts = non_consts1 },
          Variant { consts = consts2; non_consts = non_consts2 } ) ->
        if not (Target_ocaml_int.Set.equal consts1 consts2)
        then false
        else
          let tags1 = Tag.Scannable.Map.keys non_consts1 in
          let tags2 = Tag.Scannable.Map.keys non_consts2 in
          if not (Tag.Scannable.Set.equal tags1 tags2)
          then false
          else
            let field_lists1 = Tag.Scannable.Map.data non_consts1 in
            let field_lists2 = Tag.Scannable.Map.data non_consts2 in
            assert (List.compare_lengths field_lists1 field_lists2 = 0);
            List.for_all2
              (fun fields1 fields2 ->
                match fields1, fields2 with
                | Undetermined, Undetermined -> true
                | Determined _, Undetermined ->
                  (* A determined shape can be used where no shape is
                     required. *)
                  true
                | Undetermined, Determined _ -> false
                | Determined (shape1, fields1), Determined (shape2, fields2) ->
                  if not (Block_shape.equal shape1 shape2)
                  then false
                  else if List.compare_lengths fields1 fields2 <> 0
                  then false
                  else
                    List.for_all2
                      (fun { kind = _; value_subkind = d; nullable = _ }
                           { kind = _;
                             value_subkind = when_used_at;
                             nullable = _
                           } -> compatible d ~when_used_at)
                      fields1 fields2)
              field_lists1 field_lists2
      | ( Float_block { num_fields = num_fields1 },
          Float_block { num_fields = num_fields2 } ) ->
        num_fields1 = num_fields2
      (* Subkinds of [Value] may always be used at [Value] (but not the
         converse): *)
      | ( ( Variant _ | Float_block _ | Float_array | Immediate_array
          | Value_array | Generic_array | Unboxed_float32_array
          | Untagged_int_array | Untagged_int8_array | Untagged_int16_array
          | Unboxed_int32_array | Unboxed_int64_array | Unboxed_nativeint_array
          | Unboxed_vec128_array | Unboxed_vec256_array | Unboxed_vec512_array
          | Unboxed_mask_array | Unboxed_product_array | Boxed_float
          | Boxed_float32 | Boxed_int32 | Boxed_int64 | Boxed_nativeint
          | Boxed_vec128 | Boxed_vec256 | Boxed_vec512 | Boxed_mask
          | Tagged_immediate | Gc_ignorable ),
          Anything ) ->
        true
      (* Immediates are never scanned by the GC: *)
      | Tagged_immediate, Gc_ignorable -> true
      (* All specialised (boxed) array kinds may be used at kind
         [Generic_array], and [Immediate_array] may be used at kind
         [Value_array]: *)
      | (Float_array | Immediate_array | Value_array), Generic_array
      | Immediate_array, Value_array ->
        true
      (* All other combinations are incompatible: *)
      | ( ( Anything | Boxed_float | Boxed_float32 | Boxed_int32 | Boxed_int64
          | Boxed_nativeint | Boxed_vec128 | Boxed_vec256 | Boxed_vec512
          | Boxed_mask | Tagged_immediate | Gc_ignorable | Variant _
          | Float_block _ | Float_array | Immediate_array | Value_array
          | Generic_array | Unboxed_float32_array | Untagged_int_array
          | Untagged_int8_array | Untagged_int16_array | Unboxed_int32_array
          | Unboxed_int64_array | Unboxed_nativeint_array
          | Unboxed_product_array | Unboxed_vec128_array | Unboxed_vec256_array
          | Unboxed_vec512_array | Unboxed_mask_array ),
          _ ) ->
        false

    module Syntax = struct
      type subkind = t

      type named_class =
        | Any_value
        | Tagged_int_or_ooh_block
        | Tagged_int

      let class_of_name named_class ~may_be_null =
        let may_be_ooh_block, may_be_heap_block =
          match named_class with
          | Any_value -> true, true
          | Tagged_int_or_ooh_block -> true, false
          | Tagged_int -> false, false
        in
        Scannable.Class.create ~may_be_tagged_int:true ~may_be_null
          ~may_be_ooh_block ~may_be_heap_block

      let named_class cls =
        if Scannable.Class.may_be_heap_block cls
        then Any_value
        else if Scannable.Class.may_be_ooh_block cls
        then Tagged_int_or_ooh_block
        else Tagged_int

      type shaped =
        | Block of subkind
        | Variant of
            { consts : Target_ocaml_int.Set.t;
              non_consts : constructor_shape Tag.Scannable.Map.t
            }

      type t =
        | Class of Scannable.Class.t
        | Shaped of shaped
        | Unabbreviated of Scannable.Class.t
    end

    let syntax (value_subkind : value_subkind) : Syntax.t =
      match value_subkind with
      | { tagged_ints = No_tagged_ints; blocks = No_blocks; null = _ } ->
        (* A variant without constructors, which fexpr can write. *)
        Shaped
          (Variant
             { consts = Target_ocaml_int.Set.empty;
               non_consts = Tag.Scannable.Map.empty
             })
      | { tagged_ints = No_tagged_ints;
          blocks = Blocks { shape = None; location = _ };
          null = _
        }
      | { tagged_ints = Any_tagged_int;
          blocks = No_blocks | Blocks { shape = None; location = _ };
          null = _
        } ->
        Class (Scannable.to_class value_subkind)
      | { tagged_ints = Tagged_ints consts; blocks = No_blocks; null = _ } ->
        Shaped (Variant { consts; non_consts = Tag.Scannable.Map.empty })
      | { tagged_ints = No_tagged_ints;
          blocks = Blocks { shape = Some subkind; location = Ooh_or_heap };
          null = _
        } ->
        Shaped (Block subkind)
      | { tagged_ints = (Any_tagged_int | Tagged_ints _) as tagged_ints;
          blocks = Blocks { shape = Some subkind; location = Ooh_or_heap };
          null = _
        } -> (
        match[@warning "-fragile-match"] tagged_ints, subkind with
        | Tagged_ints consts, Variant { non_consts } ->
          Shaped (Variant { consts; non_consts })
        | _, _ -> Unabbreviated (Scannable.to_class value_subkind))
      | { tagged_ints = No_tagged_ints | Any_tagged_int | Tagged_ints _;
          blocks = Blocks { shape = Some _; location = Ooh | Heap };
          null = _
        }
      | { tagged_ints = Tagged_ints _;
          blocks = Blocks { shape = None; location = _ };
          null = _
        } ->
        Unabbreviated (Scannable.to_class value_subkind)

    module T0 = struct
      type nonrec t = t

      let rec print ppf t =
        let colour = Flambda_colours.subkind in
        match t with
        | Boxed_float32 ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d557}32%t" colour
            Flambda_colours.pop
        | Boxed_float ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d557}%t" colour
            Flambda_colours.pop
        | Boxed_int32 ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d7db}@<1>\u{1d7da}%t"
            colour Flambda_colours.pop
        | Boxed_int64 ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d7de}@<1>\u{1d7dc}%t"
            colour Flambda_colours.pop
        | Boxed_nativeint ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{2115}%t" colour
            Flambda_colours.pop
        | Boxed_vec128 ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d54d}128%t" colour
            Flambda_colours.pop
        | Boxed_vec256 ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d54d}256%t" colour
            Flambda_colours.pop
        | Boxed_vec512 ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>\u{1d54d}512%t" colour
            Flambda_colours.pop
        | Boxed_mask ->
          Format.fprintf ppf "%t=boxed_@<1>\u{2115}@<1>mask%t" colour
            Flambda_colours.pop
        | Variant { non_consts } ->
          print_variant ppf ~consts:Target_ocaml_int.Set.empty ~non_consts
        | Float_block { num_fields } ->
          Format.fprintf ppf "%t=Float_block(%d)%t" colour num_fields
            Flambda_colours.pop
        | Float_array ->
          Format.fprintf ppf "%t=Float_array%t" colour Flambda_colours.pop
        | Immediate_array ->
          Format.fprintf ppf "%t=Immediate_array%t" colour Flambda_colours.pop
        | Value_array ->
          Format.fprintf ppf "%t=Value_array%t" colour Flambda_colours.pop
        | Generic_array ->
          Format.fprintf ppf "%t=Generic_array%t" colour Flambda_colours.pop
        | Unboxed_float32_array ->
          Format.fprintf ppf "%t=Unboxed_float32_array%t" colour
            Flambda_colours.pop
        | Untagged_int_array ->
          Format.fprintf ppf "%t=Untagged_int_array%t" colour
            Flambda_colours.pop
        | Untagged_int8_array ->
          Format.fprintf ppf "%t=Untagged_int8_array%t" colour
            Flambda_colours.pop
        | Untagged_int16_array ->
          Format.fprintf ppf "%t=Untagged_int16_array%t" colour
            Flambda_colours.pop
        | Unboxed_int32_array ->
          Format.fprintf ppf "%t=Unboxed_int32_array%t" colour
            Flambda_colours.pop
        | Unboxed_int64_array ->
          Format.fprintf ppf "%t=Unboxed_int64_array%t" colour
            Flambda_colours.pop
        | Unboxed_nativeint_array ->
          Format.fprintf ppf "%t=Unboxed_nativeint_array%t" colour
            Flambda_colours.pop
        | Unboxed_vec128_array ->
          Format.fprintf ppf "%t=Unboxed_vec128_array%t" colour
            Flambda_colours.pop
        | Unboxed_vec256_array ->
          Format.fprintf ppf "%t=Unboxed_vec256_array%t" colour
            Flambda_colours.pop
        | Unboxed_vec512_array ->
          Format.fprintf ppf "%t=Unboxed_vec512_array%t" colour
            Flambda_colours.pop
        | Unboxed_mask_array ->
          Format.fprintf ppf "%t=Unboxed_mask_array%t" colour
            Flambda_colours.pop
        | Unboxed_product_array ->
          Format.fprintf ppf "%t=Unboxed_product_array%t" colour
            Flambda_colours.pop

      and print_non_consts ppf non_consts =
        Tag.Scannable.Map.print
          (fun ppf fields ->
            match fields with
            | Undetermined -> Format.pp_print_string ppf "?"
            | Determined (_shape, fields) ->
              Format.fprintf ppf "[%a]"
                (Format.pp_print_list ~pp_sep:Format.pp_print_space
                   print_full_kind)
                fields)
          ppf non_consts

      and print_variant ppf ~consts ~non_consts =
        Format.fprintf ppf "%t=Variant((consts (%a))@ (non_consts (%a)))%t"
          Flambda_colours.subkind Target_ocaml_int.Set.print consts
          print_non_consts non_consts Flambda_colours.pop

      and print_value_subkind ppf (value_subkind : value_subkind) =
        let nullable : Nullable.t =
          if value_subkind.null then Nullable else Non_nullable
        in
        match syntax value_subkind with
        | Class cls -> (
          match
            ( Scannable.Class.may_be_tagged_int cls,
              Scannable.Class.may_be_ooh_block cls,
              Scannable.Class.may_be_heap_block cls )
          with
          | true, true, true -> Nullable.print ppf nullable
          | true, false, false ->
            Format.fprintf ppf "%a%t=tagged_@<1>\u{2115}@<1>\u{1d55a}%t"
              Nullable.print nullable Flambda_colours.subkind
              Flambda_colours.pop
          | true, true, false ->
            Format.fprintf ppf "%a%t=gc_ignorable%t" Nullable.print nullable
              Flambda_colours.subkind Flambda_colours.pop
          | (true | false), (true | false), (true | false) ->
            (* [Scannable.Class.print] prints a class without a name of its own,
               with [null] if the class has it. *)
            Format.fprintf ppf "%t=%a%t" Flambda_colours.subkind
              Scannable.Class.print cls Flambda_colours.pop)
        | Shaped (Variant { consts; non_consts }) ->
          Nullable.print ppf nullable;
          print_variant ppf ~consts ~non_consts
        | Shaped (Block subkind) ->
          Format.fprintf ppf "%a%a" Nullable.print nullable print subkind
        | Unabbreviated _ -> print_unabbreviated_value_subkind ppf value_subkind

      and print_unabbreviated_value_subkind ppf (value_subkind : value_subkind)
          =
        let nullable : Nullable.t =
          if value_subkind.null then Nullable else Non_nullable
        in
        let sep = ref "" in
        let item fmt =
          Format.fprintf ppf "%s" !sep;
          sep := "|";
          Format.fprintf ppf fmt
        in
        Format.fprintf ppf "%a%t=(" Nullable.print nullable
          Flambda_colours.subkind;
        (match value_subkind.tagged_ints with
        | No_tagged_ints -> ()
        | Any_tagged_int -> item "tagged_int"
        | Tagged_ints consts ->
          item "consts (%a)" Target_ocaml_int.Set.print consts);
        (match value_subkind.blocks with
        | No_blocks -> ()
        | Blocks { location; shape } -> (
          item "%s"
            (match location with
            | Ooh -> "ooh_block"
            | Heap -> "heap_block"
            | Ooh_or_heap -> "block");
          match shape with
          | None -> ()
          | Some (Variant { non_consts }) ->
            (* The constant constructors are the tagged integers above. *)
            Format.fprintf ppf "=Variant(non_consts (%a))" print_non_consts
              non_consts
          | Some
              (( Boxed_float32 | Boxed_float | Boxed_int32 | Boxed_int64
               | Boxed_nativeint | Boxed_vec128 | Boxed_vec256 | Boxed_vec512
               | Boxed_mask | Float_block _ | Float_array | Immediate_array
               | Value_array | Generic_array | Unboxed_float32_array
               | Untagged_int_array | Untagged_int8_array | Untagged_int16_array
               | Unboxed_int32_array | Unboxed_int64_array
               | Unboxed_nativeint_array | Unboxed_vec128_array
               | Unboxed_vec256_array | Unboxed_vec512_array
               | Unboxed_mask_array | Unboxed_product_array ) as subkind) ->
            print ppf subkind));
        Format.fprintf ppf ")%t" Flambda_colours.pop

      and print_full_kind ppf (full_kind : full_kind) =
        match full_kind.kind with
        | Naked_number _ | Region | Rec_info -> print_kind ppf full_kind.kind
        | Value ->
          (* Temporary: the conversion of the stored subkind. Removed by "Store
             the subkind of a Flambda 2 kind as a Scannable.t". *)
          Format.fprintf ppf "@[%a%a@]" print_kind full_kind.kind
            print_value_subkind
            (value_subkind_of_stored full_kind)

      let compare = Stdlib.compare

      let equal t1 t2 = compare t1 t2 = 0

      let hash = Hashtbl.hash
    end

    include Container_types.Make (T0)

    let print_full_kind = T0.print_full_kind
  end

  module Value_subkind = struct
    type t =
      (Target_ocaml_int.Set.t, Non_null_value_subkind.t option) Scannable.t
  end

  type full_kind = Non_null_value_subkind.full_kind

  type t = full_kind

  (* Temporary: a kind is built from the stored form of its subkind. Removed by
     "Store the subkind of a Flambda 2 kind as a Scannable.t". *)
  let of_stored_subkind (value_subkind : Stored_subkind.t)
      (nullable : Nullable.t) : t =
    { kind = value; value_subkind; nullable }

  module Syntax = Non_null_value_subkind.Syntax

  let create (subkind : Non_null_value_subkind.t) (nullable : Nullable.t) : t =
    (* Temporary: the stored form of the shape of a block. Removed by "Store the
       subkind of a Flambda 2 kind as a Scannable.t". *)
    let value_subkind : Stored_subkind.t =
      match subkind with
      | Variant { non_consts } ->
        Variant { consts = Target_ocaml_int.Set.empty; non_consts }
      | Float_block { num_fields } -> Float_block { num_fields }
      | Boxed_float32 -> Boxed_float32
      | Boxed_float -> Boxed_float
      | Boxed_int32 -> Boxed_int32
      | Boxed_int64 -> Boxed_int64
      | Boxed_nativeint -> Boxed_nativeint
      | Boxed_vec128 -> Boxed_vec128
      | Boxed_vec256 -> Boxed_vec256
      | Boxed_vec512 -> Boxed_vec512
      | Boxed_mask -> Boxed_mask
      | Float_array -> Float_array
      | Immediate_array -> Immediate_array
      | Value_array -> Value_array
      | Generic_array -> Generic_array
      | Unboxed_float32_array -> Unboxed_float32_array
      | Untagged_int_array -> Untagged_int_array
      | Untagged_int8_array -> Untagged_int8_array
      | Untagged_int16_array -> Untagged_int16_array
      | Unboxed_int32_array -> Unboxed_int32_array
      | Unboxed_int64_array -> Unboxed_int64_array
      | Unboxed_nativeint_array -> Unboxed_nativeint_array
      | Unboxed_vec128_array -> Unboxed_vec128_array
      | Unboxed_vec256_array -> Unboxed_vec256_array
      | Unboxed_vec512_array -> Unboxed_vec512_array
      | Unboxed_mask_array -> Unboxed_mask_array
      | Unboxed_product_array -> Unboxed_product_array
    in
    of_stored_subkind value_subkind nullable

  (* Temporary: a kind that can be stored and that has every value of the class.
     It is exact for the classes that the callers pass. Replaced by "Store the
     subkind of a Flambda 2 kind as a Scannable.t". *)
  let of_scannable_class cls =
    let value_subkind : Stored_subkind.t =
      match Syntax.named_class cls with
      | Any_value -> Anything
      | Tagged_int_or_ooh_block -> Gc_ignorable
      | Tagged_int -> Tagged_immediate
    in
    of_stored_subkind value_subkind
      (if Scannable.Class.may_be_null cls then Nullable else Non_nullable)

  let variant ~consts ~non_consts (nullable : Nullable.t) : t =
    of_stored_subkind (Variant { consts; non_consts }) nullable

  let syntax (t : t) : Syntax.t =
    match t.kind with
    | Naked_number _ | Region | Rec_info ->
      Misc.fatal_errorf "Only a value kind has a syntax: %a"
        Non_null_value_subkind.print_full_kind t
    | Value ->
      Non_null_value_subkind.syntax
        (Non_null_value_subkind.value_subkind_of_stored t)

  let anything kind : t =
    match kind with
    | Value -> of_scannable_class any_value_class
    | Naked_number _ | Region | Rec_info ->
      { kind; value_subkind = Anything; nullable = Non_nullable }

  let compatible (t : t) ~(when_used_at : t) =
    equal t.kind when_used_at.kind
    && Non_null_value_subkind.compatible t.value_subkind
         ~when_used_at:when_used_at.value_subkind

  let kind (t : t) = t.kind

  let value_subkind (t : t) : Value_subkind.t =
    match t.kind with
    | Value -> Non_null_value_subkind.value_subkind_of_stored t
    | Naked_number _ | Region | Rec_info ->
      Misc.fatal_errorf "Only a value kind has a value subkind: %a"
        Non_null_value_subkind.print_full_kind t

  let scannable_class (t : t) = Scannable.to_class (value_subkind t)

  let non_null_value_subkind (t : t) = t.value_subkind

  let nullable (t : t) = t.nullable

  let any_value = anything value

  let any_non_null_value = of_scannable_class any_non_null_value_class

  let naked_immediate = anything naked_immediate

  let naked_float32 = anything naked_float32

  let naked_float = anything naked_float

  let naked_int8 = anything naked_int8

  let naked_int16 = anything naked_int16

  let naked_int32 = anything naked_int32

  let naked_int64 = anything naked_int64

  let naked_nativeint = anything naked_nativeint

  let naked_vec128 = anything naked_vec128

  let naked_vec256 = anything naked_vec256

  let naked_vec512 = anything naked_vec512

  let naked_mask = anything naked_mask

  let region = anything region

  let boxed_float32 = create Boxed_float32 Non_nullable

  let boxed_float = create Boxed_float Non_nullable

  let boxed_int32 = create Boxed_int32 Non_nullable

  let boxed_int64 = create Boxed_int64 Non_nullable

  let boxed_nativeint = create Boxed_nativeint Non_nullable

  let boxed_vec128 = create Boxed_vec128 Non_nullable

  let boxed_vec256 = create Boxed_vec256 Non_nullable

  let boxed_vec512 = create Boxed_vec512 Non_nullable

  let boxed_mask = create Boxed_mask Non_nullable

  let tagged_immediate = of_scannable_class tagged_int_class

  let rec_info = anything rec_info

  let float_array = create Float_array Non_nullable

  let immediate_array = create Immediate_array Non_nullable

  let value_array = create Value_array Non_nullable

  let generic_array = create Generic_array Non_nullable

  let unboxed_vec128_array = create Unboxed_vec128_array Non_nullable

  let unboxed_vec256_array = create Unboxed_vec256_array Non_nullable

  let unboxed_vec512_array = create Unboxed_vec512_array Non_nullable

  let unboxed_mask_array = create Unboxed_mask_array Non_nullable

  let unboxed_product_array = create Unboxed_product_array Non_nullable

  let block tag fields =
    if List.exists (fun (t : t) -> not (equal t.kind Value)) fields
    then
      Misc.fatal_error
        "Block with fields of non-Value kind (use \
         [Flambda_kind.With_subkind.float_block] for float records)";
    match Tag.Scannable.of_tag tag with
    | Some tag ->
      variant ~consts:Target_ocaml_int.Set.empty
        ~non_consts:
          (Tag.Scannable.Map.singleton tag
             (Non_null_value_subkind.Determined
                (Block_shape.Scannable Value_only, fields)))
        Non_nullable
    | None -> Misc.fatal_errorf "Tag %a is not scannable" Tag.print tag

  let float_block ~num_fields = create (Float_block { num_fields }) Non_nullable

  let of_naked_number_kind (naked_number_kind : Naked_number_kind.t) =
    match naked_number_kind with
    | Naked_immediate -> naked_immediate
    | Naked_float -> naked_float
    | Naked_float32 -> naked_float32
    | Naked_int8 -> naked_int8
    | Naked_int16 -> naked_int16
    | Naked_int32 -> naked_int32
    | Naked_int64 -> naked_int64
    | Naked_nativeint -> naked_nativeint
    | Naked_vec128 -> naked_vec128
    | Naked_vec256 -> naked_vec256
    | Naked_vec512 -> naked_vec512
    | Naked_mask -> naked_mask

  let naked_of_boxable_number (boxable_number : Boxable_number.t) =
    match boxable_number with
    | Naked_float32 -> naked_float32
    | Naked_float -> naked_float
    | Naked_int32 -> naked_int32
    | Naked_int64 -> naked_int64
    | Naked_nativeint -> naked_nativeint
    | Naked_vec128 -> naked_vec128
    | Naked_vec256 -> naked_vec256
    | Naked_vec512 -> naked_vec512
    | Naked_mask -> naked_mask

  let boxed_of_boxable_number (boxable_number : Boxable_number.t) =
    match boxable_number with
    | Naked_float32 -> boxed_float32
    | Naked_float -> boxed_float
    | Naked_int32 -> boxed_int32
    | Naked_int64 -> boxed_int64
    | Naked_nativeint -> boxed_nativeint
    | Naked_vec128 -> boxed_vec128
    | Naked_vec256 -> boxed_vec256
    | Naked_vec512 -> boxed_vec512
    | Naked_mask -> boxed_mask

  let rec from_lambda_value_kind (vk : Lambda.value_kind) ~machine_width =
    let value_subkind : Stored_subkind.t =
      match vk.raw_kind with
      | Pgenval -> Anything
      | Pboxedfloatval Boxed_float64 -> Boxed_float
      | Pboxedfloatval Boxed_float32 -> Boxed_float32
      | Pboxedintval Boxed_int32 -> Boxed_int32
      | Pboxedintval Boxed_int64 -> Boxed_int64
      | Pboxedintval Boxed_nativeint -> Boxed_nativeint
      | Pboxedvectorval Boxed_vec128 -> Boxed_vec128
      | Pboxedvectorval Boxed_vec256 -> Boxed_vec256
      | Pboxedvectorval Boxed_vec512 -> Boxed_vec512
      | Pboxedmaskval -> Boxed_mask
      | Pintval -> Tagged_immediate
      | Pgcignorableval -> Gc_ignorable
      | Pvariant { consts; non_consts } -> (
        match consts, non_consts with
        | [], [] -> Misc.fatal_error "[Pvariant] with no constructors at all"
        | [], [(tag, shape)] when tag = Obj.double_array_tag -> (
          (* If we have [Obj.double_array_tag] here, this is always an all-float
             block, not an array. *)
          (* CR vlaviron: change the Lambda type *)
          match shape with
          | Constructor_shape_uniform fields ->
            Float_block { num_fields = List.length fields }
          | Constructor_shape_undetermined -> Anything
          | Constructor_shape_mixed _ ->
            Misc.fatal_error "Invalid constructor shape for a float record")
        | [], _ :: _ | _ :: _, [] | _ :: _, _ :: _ ->
          let consts =
            Target_ocaml_int.Set.of_list
              (List.map
                 (fun const -> Target_ocaml_int.of_int machine_width const)
                 consts)
          in
          let non_consts =
            List.fold_left
              (fun non_consts (tag, shape) ->
                match Tag.Scannable.create tag with
                | Some tag ->
                  let shape_and_fields :
                      Non_null_value_subkind.constructor_shape =
                    (* CR mshinwell/vlaviron: In both of these cases it would be
                       nice to propagate immediacy information. *)
                    match (shape : Lambda.constructor_shape) with
                    | Constructor_shape_undetermined -> Undetermined
                    | Constructor_shape_uniform fields ->
                      Determined
                        ( Scannable Value_only,
                          List.map
                            (from_lambda_value_kind ~machine_width)
                            fields )
                    | Constructor_shape_mixed mixed_block_shape ->
                      let mixed_block_shape =
                        Mixed_block_lambda_shape.of_mixed_block_elements
                          ~print_locality:(fun ppf () ->
                            Format.fprintf ppf "()")
                          mixed_block_shape
                      in
                      let from_mixed_block_element :
                          _
                          Mixed_block_lambda_shape.Singleton_mixed_block_element
                          .t ->
                          t = function
                        | Value (value_kind : Lambda.value_kind) ->
                          from_lambda_value_kind value_kind ~machine_width
                        | Float_boxed _ | Float64 -> naked_float
                        | Float32 -> naked_float32
                        | Bits8 -> naked_int8
                        | Bits16 -> naked_int16
                        | Bits32 -> naked_int32
                        | Bits64 -> naked_int64
                        | Vec128 -> naked_vec128
                        | Vec256 -> naked_vec256
                        | Vec512 -> naked_vec512
                        | Mask -> naked_mask
                        | Word -> naked_nativeint
                        | Untagged_immediate -> naked_immediate
                      in
                      let fields : t list =
                        let flattened_reordered_shape =
                          Mixed_block_lambda_shape.flattened_reordered_shape
                            mixed_block_shape
                        in
                        Array.to_list
                          (Array.map from_mixed_block_element
                             flattened_reordered_shape)
                      in
                      let block_shape : Block_shape.t =
                        Scannable
                          (Scannable_block_shape.from_mixed_block_shape
                             mixed_block_shape)
                      in
                      Determined (block_shape, fields)
                  in
                  Tag.Scannable.Map.add tag shape_and_fields non_consts
                | None ->
                  Misc.fatal_errorf "Non-scannable tag %d in [Pvariant]" tag)
              Tag.Scannable.Map.empty non_consts
          in
          Variant { consts; non_consts })
      | Parrayval Pfloatarray -> Float_array
      | Parrayval Pintarray -> Immediate_array
      | Parrayval Paddrarray -> Value_array
      | Parrayval Pgcignorableaddrarray -> Value_array
      | Parrayval Pgenarray -> Generic_array
      | Parrayval (Punboxedfloatarray Unboxed_float64) -> Float_array
      | Parrayval (Punboxedfloatarray Unboxed_float32) -> Unboxed_float32_array
      | Parrayval (Punboxedoruntaggedintarray Untagged_int) ->
        Untagged_int_array
      | Parrayval (Punboxedoruntaggedintarray Untagged_int8) ->
        Untagged_int8_array
      | Parrayval (Punboxedoruntaggedintarray Untagged_int16) ->
        Untagged_int16_array
      | Parrayval (Punboxedoruntaggedintarray Unboxed_int32) ->
        Unboxed_int32_array
      | Parrayval (Punboxedoruntaggedintarray Unboxed_int64) ->
        Unboxed_int64_array
      | Parrayval (Punboxedoruntaggedintarray Unboxed_nativeint) ->
        Unboxed_nativeint_array
      | Parrayval (Punboxedvectorarray Unboxed_vec128) -> Unboxed_vec128_array
      | Parrayval (Punboxedvectorarray Unboxed_vec256) -> Unboxed_vec256_array
      | Parrayval (Punboxedvectorarray Unboxed_vec512) -> Unboxed_vec512_array
      | Parrayval Punboxedmaskarray -> Unboxed_mask_array
      | Parrayval (Pgcscannableproductarray _ | Pgcignorableproductarray _) ->
        Unboxed_product_array
      | Parrayval Punspecializedarray ->
        Misc.fatal_error
          "Flambda_kind.from_lambda_value_kind: Punspecializedarray"
    in
    let nullable : Nullable.t =
      match vk.nullable with
      | Nullable -> Nullable
      | Non_nullable -> Non_nullable
    in
    of_stored_subkind value_subkind nullable

  let from_lambda_values_and_unboxed_numbers_only (layout : Lambda.layout)
      ~machine_width =
    match layout with
    | Pvalue vk -> from_lambda_value_kind vk ~machine_width
    | Punboxed_float Unboxed_float64 -> naked_float
    | Punboxed_float Unboxed_float32 -> naked_float32
    | Punboxed_or_untagged_integer Untagged_int8 -> naked_int8
    | Punboxed_or_untagged_integer Untagged_int16 -> naked_int16
    | Punboxed_or_untagged_integer Unboxed_int32 -> naked_int32
    | Punboxed_or_untagged_integer Unboxed_int64 -> naked_int64
    | Punboxed_or_untagged_integer Unboxed_nativeint -> naked_nativeint
    | Punboxed_or_untagged_integer Untagged_int -> naked_immediate
    | Punboxed_vector Unboxed_vec128 -> naked_vec128
    | Punboxed_vector Unboxed_vec256 -> naked_vec256
    | Punboxed_vector Unboxed_vec512 -> naked_vec512
    | Punboxed_mask -> naked_mask
    | Pvoid | Punboxed_product _ | Ptop | Pbottom ->
      Misc.fatal_errorf
        "Flambda_kind.from_lambda_values_and_unboxed_numbers_only: cannot \
         convert %a"
        Printlambda.layout layout
    | Psplicevar ident -> Lambda.fatal_error_unevaluated_splice_var ident

  include Container_types.Make (struct
    type nonrec t = t

    let print = Non_null_value_subkind.print_full_kind

    let compare
        ({ kind = kind1; value_subkind = value_subkind1; nullable = nullable1 } :
          t)
        ({ kind = kind2; value_subkind = value_subkind2; nullable = nullable2 } :
          t) =
      let c = compare kind1 kind2 in
      if c <> 0
      then c
      else
        let c = Stdlib.compare value_subkind1 value_subkind2 in
        if c <> 0 then c else Nullable.compare nullable1 nullable2

    let equal t1 t2 = compare t1 t2 = 0

    let hash ({ kind; value_subkind; nullable } : t) =
      Hashtbl.hash
        (hash kind, Hashtbl.hash value_subkind, Nullable.hash nullable)
  end)

  let has_useful_subkind_info (t : t) =
    match t.kind with
    | Value -> not (equal t any_value)
    | Naked_number _ | Rec_info | Region -> false

  let erase_subkind (t : t) : t =
    match t.kind with
    | Value -> any_value
    | Naked_number _ | Rec_info | Region -> t

  let equal_ignoring_subkind t1 t2 = equal (erase_subkind t1) (erase_subkind t2)

  let must_be_gc_scannable (t : t) =
    match t.kind with
    | Value -> not (Scannable.Class.is_gc_ignorable (scannable_class t))
    | Naked_number _ | Region | Rec_info -> false

  let is_tagged_int_or_null (t : t) =
    match t.kind with
    | Value ->
      Scannable.Class.le (scannable_class t) Lambda.tagged_int_or_null_class
    | Naked_number _ | Region | Rec_info -> false
end

module Flat_suffix_element = struct
  include Flat_suffix_element0

  let to_kind_with_subkind t =
    match t with
    | Naked_float -> With_subkind.naked_float
    | Naked_float32 -> With_subkind.naked_float32
    | Naked_int8 -> With_subkind.naked_int8
    | Naked_int16 -> With_subkind.naked_int16
    | Naked_int32 -> With_subkind.naked_int32
    | Naked_int64 -> With_subkind.naked_int64
    | Naked_nativeint -> With_subkind.naked_nativeint
    | Naked_immediate -> With_subkind.naked_immediate
    | Naked_vec128 -> With_subkind.naked_vec128
    | Naked_vec256 -> With_subkind.naked_vec256
    | Naked_vec512 -> With_subkind.naked_vec512
    | Naked_mask -> With_subkind.naked_mask
end

module Standard_int_or_float = struct
  type t =
    | Tagged_immediate
    | Naked_immediate
    | Naked_float32
    | Naked_float
    | Naked_int8
    | Naked_int16
    | Naked_int32
    | Naked_int64
    | Naked_nativeint

  let of_standard_int (t : Standard_int.t) : t =
    match t with
    | Tagged_immediate -> Tagged_immediate
    | Naked_immediate -> Naked_immediate
    | Naked_int8 -> Naked_int8
    | Naked_int16 -> Naked_int16
    | Naked_int32 -> Naked_int32
    | Naked_int64 -> Naked_int64
    | Naked_nativeint -> Naked_nativeint

  let to_kind t : kind =
    match t with
    | Tagged_immediate -> Value
    | Naked_immediate -> Naked_number Naked_immediate
    | Naked_float32 -> Naked_number Naked_float32
    | Naked_float -> Naked_number Naked_float
    | Naked_int8 -> Naked_number Naked_int8
    | Naked_int16 -> Naked_number Naked_int16
    | Naked_int32 -> Naked_number Naked_int32
    | Naked_int64 -> Naked_number Naked_int64
    | Naked_nativeint -> Naked_number Naked_nativeint

  include Container_types.Make (struct
    type nonrec t = t

    let print ppf t =
      match t with
      | Tagged_immediate -> Format.pp_print_string ppf "Tagged_immediate"
      | Naked_immediate -> Format.pp_print_string ppf "Naked_immediate"
      | Naked_float32 -> Format.pp_print_string ppf "Naked_float32"
      | Naked_float -> Format.pp_print_string ppf "Naked_float"
      | Naked_int8 -> Format.pp_print_string ppf "Naked_int8"
      | Naked_int16 -> Format.pp_print_string ppf "Naked_int16"
      | Naked_int32 -> Format.pp_print_string ppf "Naked_int32"
      | Naked_int64 -> Format.pp_print_string ppf "Naked_int64"
      | Naked_nativeint -> Format.pp_print_string ppf "Naked_nativeint"

    let compare = (Stdlib.compare : t -> t -> int)

    let equal = (Stdlib.( = ) : t -> t -> bool)

    let hash = (Hashtbl.hash : t -> int)
  end)

  let print_lowercase ppf t =
    match t with
    | Tagged_immediate -> Format.pp_print_string ppf "tagged_immediate"
    | Naked_immediate -> Format.pp_print_string ppf "naked_immediate"
    | Naked_float32 -> Format.pp_print_string ppf "naked_float32"
    | Naked_float -> Format.pp_print_string ppf "naked_float"
    | Naked_int8 -> Format.pp_print_string ppf "naked_int8"
    | Naked_int16 -> Format.pp_print_string ppf "naked_int16"
    | Naked_int32 -> Format.pp_print_string ppf "naked_int32"
    | Naked_int64 -> Format.pp_print_string ppf "naked_int64"
    | Naked_nativeint -> Format.pp_print_string ppf "naked_nativeint"

  let to_kind_with_subkind t =
    match t with
    | Tagged_immediate -> With_subkind.tagged_immediate
    | Naked_immediate | Naked_float32 | Naked_float | Naked_int8 | Naked_int16
    | Naked_int32 | Naked_int64 | Naked_nativeint ->
      With_subkind.anything (to_kind t)
end
