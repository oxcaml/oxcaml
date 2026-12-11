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

(** Kinds and subkinds of Flambda types. *)

module Naked_number_kind : sig
  type t =
    (* CR mshinwell: I think we should consider renaming [Naked_immediate] to
       [Naked_int] or (maybe better) [Naked_int31_63], to avoid confusion with
       [Lambda.Const_naked_immediate]. *)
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

  val print : Format.formatter -> t -> unit

  val equal : t -> t -> bool
end

(** The kinds themselves. *)
type t = private
  | Value  (** OCaml values, either immediates or pointers. *)
  | Naked_number of Naked_number_kind.t
      (** The kind of unboxed numbers and untagged immediates. *)
  | Region
      (** Values which have been introduced by Flambda and are never accessible
          at the source language level (for example sets of closures). *)
  | Rec_info
      (** Recursion depths of identifiers. Like [Region], not accessible at the
          source level, but also not accessible at run time. *)

type kind = t

(** Constructors for the various kinds. *)
val value : t

val naked_number : Naked_number_kind.t -> t

val naked_immediate : t

val naked_float32 : t

val naked_float : t

val naked_int8 : t

val naked_int16 : t

val naked_int32 : t

val naked_int64 : t

val naked_nativeint : t

val naked_vec128 : t

val naked_vec256 : t

val naked_vec512 : t

val naked_mask : t

val region : t

val rec_info : t

val is_value : t -> bool

val is_naked_float : t -> bool

include Container_types.S with type t := t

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

module Mixed_block_lambda_shape = Mixed_block_shape

module Mixed_block_shape : sig
  type t

  val field_kinds : t -> kind array

  val value_prefix_size : t -> int

  val flat_suffix : t -> flat_suffix_element array

  val size_in_words : t -> int

  val offset_in_words : t -> int -> int

  val equal : t -> t -> bool

  val compare : t -> t -> int

  val print : Format.formatter -> t -> unit

  val from_prefix_size_and_suffix_elements :
    int -> flat_suffix_element list -> t
end

module Scannable_block_shape : sig
  type t =
    | Value_only
    | Mixed_record of Mixed_block_shape.t

  (** For now if two block shapes do not compare as equal they will be
      incompatible. If that changes, a [compatible] function will be introduced.
  *)
  val equal : t -> t -> bool

  val compare : t -> t -> int

  val print : Format.formatter -> t -> unit

  val element_kind : t -> int -> kind

  val from_mixed_block_shape : _ Mixed_block_lambda_shape.t -> t
end

module Block_shape : sig
  type t =
    | Scannable of Scannable_block_shape.t
    | Float_record

  val equal : t -> t -> bool

  val compare : t -> t -> int

  val print : Format.formatter -> t -> unit

  val element_kind : t -> int -> kind
end

module Standard_int : sig
  (** "Standard" because these correspond to the usual representations of tagged
      immediates, 32-bit, 64-bit and native integers as expected by the
      operations in [Flambda_primitive]. *)
  type t =
    | Tagged_immediate
    | Naked_immediate
    | Naked_int8
    | Naked_int16
    | Naked_int32
    | Naked_int64
    | Naked_nativeint

  val to_kind : t -> kind

  val print_lowercase : Format.formatter -> t -> unit

  include Container_types.S with type t := t
end

module Boxable_number : sig
  (** These kinds are those of the numbers for which a tailored boxed
      representation exists. *)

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

  val unboxed_kind : t -> kind

  val print_lowercase : Format.formatter -> t -> unit

  val print_lowercase_short : Format.formatter -> t -> unit

  include Container_types.S with type t := t
end

module With_subkind : sig
  type full_kind

  module Nullable : sig
    type t =
      | Nullable
      | Non_nullable
  end

  (* Temporary: the form in which the subkind of a kind is stored. Later changes
     make the code that reads a kind use [value_subkind] instead. A subkind is
     stored for every kind, even though it is only relevant for [Value] kinds.
     Other kinds use the [Anything] constructor. Removed by "Store the subkind
     of a Flambda 2 kind as a Scannable.t". *)
  module Stored_subkind : sig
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
          (** A value that the GC need not scan, but that is not known to be a
              tagged immediate: it may be a pointer to a block outside the OCaml
              heap. *)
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
  end

  (** The known shapes of blocks. *)
  module Non_null_value_subkind : sig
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
          (** A block with one of these tags. The map is not empty in a subkind
              that [value_subkind] returns: a variant with an empty [non_consts]
              map has [No_blocks]. [create] and [variant] accept an empty map:
              the kind that they build has [No_blocks]. *)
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

    and constructor_shape = Stored_subkind.constructor_shape =
      | Undetermined
      | Determined of Block_shape.t * full_kind list
  end

  module Value_subkind : sig
    (** Whether a value may be null, which tagged integers it may be, whether
        the GC manages its blocks and what shape they have, or [None] if their
        shape is not known. The constant constructors of a variant are its
        [tagged_ints]. *)
    type t =
      (Target_ocaml_int.Set.t, Non_null_value_subkind.t option) Scannable.t
  end

  type t = full_kind

  (** A block of known shape, either a block that the GC manages or a block that
      the GC does not manage, or null if the [Nullable.t] allows it. *)
  val create : Non_null_value_subkind.t -> Nullable.t -> t

  (** The values of a variant type with these constructors, or null if the
      [Nullable.t] allows it. *)
  val variant :
    consts:Target_ocaml_int.Set.t ->
    non_consts:Non_null_value_subkind.constructor_shape Tag.Scannable.Map.t ->
    Nullable.t ->
    t

  (** How a value kind is written, in fexpr and by the printer of kinds. A fexpr
      name describes the values of a kind other than null, so a fexpr writer
      reads from [nullable] whether the kind has null. [Shaped] has no null
      flag. The class of [Class] and of [Unabbreviated] has null if and only if
      the kind has. *)
  module Syntax : sig
    (** The classes that have a name in fexpr. The name says what a value is if
        it is not null. *)
    type named_class =
      | Any_value  (** A tagged integer or any block. *)
      | Tagged_int_or_ooh_block
          (** A tagged integer or a block that the GC does not manage. *)
      | Tagged_int

    (** The named class with these values, and with null if [may_be_null]. *)
    val class_of_name : named_class -> may_be_null:bool -> Scannable.Class.t

    (** The smallest named class that has every value of the given class, apart
        from null. *)
    val named_class : Scannable.Class.t -> named_class

    type shaped =
      | Block of Non_null_value_subkind.t
          (** A block of known shape and no tagged integer. The location of the
              block is [Ooh_or_heap]: it may be a block that the GC manages or a
              block that the GC does not manage. A [Block (Variant _)] is a
              variant with no constant constructor, and a writer writes it as a
              variant. *)
      | Variant of
          { consts : Target_ocaml_int.Set.t;
            non_consts :
              Non_null_value_subkind.constructor_shape Tag.Scannable.Map.t
          }
          (** A set of tagged integers, the constant constructors, with no
              blocks or with a variant shape whose location is [Ooh_or_heap].
              Also a subkind with no tagged integer and no blocks, which is
              written as the variant with no constructors. A variant shape with
              no tagged integer whose location is [Ooh_or_heap] is a
              [Block (Variant _)]. *)

    type t =
      | Class of Scannable.Class.t
          (** Nothing known but the class. It has null if and only if the kind
              has. The class may have no name in fexpr; a fexpr writer then
              writes [named_class] of it, which is larger. *)
      | Shaped of shaped
      | Unabbreviated of Scannable.Class.t
          (** The subkind has no syntax of its own. The argument is its class.
              Fexpr writes the smallest named class that contains that class, so
              it loses what else is known. The printer of kinds writes the null
              flag, the tagged integers, the location of the blocks and their
              shape. *)
  end

  (** Fails if the kind is not [Value]. *)
  val syntax : t -> Syntax.t

  (** A value of the given class, with no known shape. The result has every
      value of the class. It may have more: at present a kind stores one of the
      three named classes of [Syntax], with or without null, so the result is
      the smallest of those that contains the class. For example, the class with
      only blocks that the GC manages gives the kind of any value but null. *)
  val of_scannable_class : Scannable.Class.t -> t

  (** The class of a value, forgetting any shape:
      [Scannable.to_class (value_subkind t)]. Like [value_subkind], it stops
      with a fatal error for a kind that is not [Value].
      [scannable_class (of_scannable_class cls)] has every value of [cls] and
      may have more. *)
  val scannable_class : t -> Scannable.Class.t

  val anything : kind -> t

  val kind : t -> kind

  (** What a value of this kind may be.

      A variant has [Blocks] if it has a non-constant constructor. Only the tags
      are looked at, not the kinds of the fields: a constructor with a field
      whose kind has no value still gives [Blocks], although no block has that
      shape.

      Only a [Value] kind has values: for any other kind this stops with a fatal
      error. *)
  val value_subkind : t -> Value_subkind.t

  (* Temporary: the stored form of the subkind. Removed by "Store the subkind of
     a Flambda 2 kind as a Scannable.t". *)
  val non_null_value_subkind : t -> Stored_subkind.t

  val nullable : t -> Nullable.t

  val has_useful_subkind_info : t -> bool

  (* Note: all constructors below assume non-nullability, except when noted *)

  (* [any_value] is nullable *)
  val any_value : t

  val any_non_null_value : t

  val naked_immediate : t

  val naked_float32 : t

  val naked_float : t

  val naked_int8 : t

  val naked_int16 : t

  val naked_int32 : t

  val naked_int64 : t

  val naked_nativeint : t

  val naked_vec128 : t

  val naked_vec256 : t

  val naked_vec512 : t

  val naked_mask : t

  val region : t

  val boxed_float : t

  val boxed_int32 : t

  val boxed_int64 : t

  val boxed_nativeint : t

  val boxed_vec128 : t

  val boxed_mask : t

  val tagged_immediate : t

  val rec_info : t

  val float_array : t

  val immediate_array : t

  val value_array : t

  val generic_array : t

  val unboxed_vec128_array : t

  val unboxed_vec256_array : t

  val unboxed_vec512_array : t

  val unboxed_mask_array : t

  val unboxed_product_array : t

  val block : Tag.t -> t list -> t

  val float_block : num_fields:int -> t

  val of_naked_number_kind : Naked_number_kind.t -> t

  val naked_of_boxable_number : Boxable_number.t -> t

  val boxed_of_boxable_number : Boxable_number.t -> t

  (* Nullability is taken from the Lambda value kind *)
  val from_lambda_value_kind :
    Lambda.value_kind -> machine_width:Target_system.Machine_width.t -> t

  (* Nullability is taken from the Lambda value kind *)
  val from_lambda_values_and_unboxed_numbers_only :
    Lambda.layout -> machine_width:Target_system.Machine_width.t -> t

  (** If the two kinds do not have the same [Flambda_kind.t], the answer is
      [false]. If they have the same [Flambda_kind.t] and it is not [Value], the
      answer is [true]. The rest is about two [Value] kinds.

      If the answer is [true], every value of kind [t] is of kind
      [when_used_at].

      The answer [false] proves nothing. It is given for some pairs of block
      shapes of which the first is included in the second, such as two variants
      whose blocks do not have the same set of tags. In particular, [false] in
      both directions does not mean that no value has both kinds. *)
  val compatible : t -> when_used_at:t -> bool

  val erase_subkind : t -> t

  include Container_types.S with type t := t

  val equal_ignoring_subkind : t -> t -> bool

  (** Whether a value of this kind may be a block that the GC manages. [false]
      for a kind that is not [Value]. *)
  val must_be_gc_scannable : t -> bool

  (** Whether the class of this kind has only tagged integers and null. Every
      value of the kind is then a tagged integer or null. [false] for a kind
      that is not [Value]. *)
  val is_tagged_int_or_null : t -> bool
end

module Flat_suffix_element : sig
  type t = flat_suffix_element

  val naked_float : t

  val kind : t -> kind

  val from_singleton_mixed_block_element :
    _ Mixed_block_lambda_shape.Singleton_mixed_block_element.t -> t

  val print : Format.formatter -> t -> unit

  val compare : t -> t -> int

  val to_kind_with_subkind : t -> With_subkind.t
end

module Standard_int_or_float : sig
  (** The same as [Standard_int], but also permitting naked floats. *)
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

  val of_standard_int : Standard_int.t -> t

  val to_kind : t -> kind

  val to_kind_with_subkind : t -> With_subkind.t

  val print_lowercase : Format.formatter -> t -> unit

  include Container_types.S with type t := t
end
