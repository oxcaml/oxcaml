(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2020 OCamlPro SAS                                    *)
(*   Copyright 2014--2020 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** The underlying implementation for [Variable], [Symbol], [Name],
    [Reg_width_const], [Simple], [Code_id] and [Code_id_or_symbol]. These values
    are all represented as integers. *)

module Const : sig
  type t = private Table_by_int_id.Id.t

  type importer

  include Container_types.S with type t := t

  val const_true : Target_system.Machine_width.t -> t

  val const_false : Target_system.Machine_width.t -> t

  val untagged_const_true : Target_system.Machine_width.t -> t

  val untagged_const_false : Target_system.Machine_width.t -> t

  val untagged_const_zero : Target_system.Machine_width.t -> t

  val untagged_const_int : Target_ocaml_int.t -> t

  val const_zero : Target_system.Machine_width.t -> t

  val const_one : Target_system.Machine_width.t -> t

  val const_unit : Target_system.Machine_width.t -> t

  val const_int : Target_ocaml_int.t -> t

  val const_null : t

  val const_poison : Flambda_kind.t -> string -> t

  (** [naked_immediate] is similar to [naked_nativeint], but represents integers
      of width [n - 1] bits, where [n] is the native machine width. (By
      contrast, [naked_nativeint] represents integers of width [n] bits.) *)
  val naked_immediate : Target_ocaml_int.t -> t

  val tagged_immediate : Target_ocaml_int.t -> t

  val naked_float32 : Numeric_types.Float32_by_bit_pattern.t -> t

  val naked_float : Numeric_types.Float_by_bit_pattern.t -> t

  val naked_int8 : Numeric_types.Int8.t -> t

  val naked_int16 : Numeric_types.Int16.t -> t

  val naked_int32 : Int32.t -> t

  val naked_int64 : Int64.t -> t

  val naked_nativeint : Targetint_32_64.t -> t

  val naked_vec128 : Vector_types.Vec128.Bit_pattern.t -> t

  val naked_vec256 : Vector_types.Vec256.Bit_pattern.t -> t

  val naked_vec512 : Vector_types.Vec512.Bit_pattern.t -> t

  val naked_mask : Vector_types.Mask.Bit_pattern.t -> t

  module Descr : sig
    type t = private
      | Naked_immediate of Target_ocaml_int.t
      | Tagged_immediate of Target_ocaml_int.t
      | Naked_float32 of Numeric_types.Float32_by_bit_pattern.t
      | Naked_float of Numeric_types.Float_by_bit_pattern.t
      | Naked_int8 of Numeric_types.Int8.t
      | Naked_int16 of Numeric_types.Int16.t
      | Naked_int32 of Int32.t
      | Naked_int64 of Int64.t
      | Naked_nativeint of Targetint_32_64.t
      | Naked_vec128 of Vector_types.Vec128.Bit_pattern.t
      | Naked_vec256 of Vector_types.Vec256.Bit_pattern.t
      | Naked_vec512 of Vector_types.Vec512.Bit_pattern.t
      | Naked_mask of Vector_types.Mask.Bit_pattern.t
      | Null
      | Poison of Flambda_kind.t * string

    include Container_types.S with type t := t
  end

  val descr : t -> Descr.t

  val export : Set.t -> importer

  val import : importer -> t -> t
end

module Variable : sig
  type t = private Table_by_int_id.Id.t

  type importer

  include Container_types.S_plus_iterator with type t := t

  module Lmap : Lmap.S with type key := t

  val create : ?user_visible:unit -> string -> Flambda_kind.t -> t

  val create_in_compilation_unit :
    compilation_unit:Compilation_unit.t ->
    ?user_visible:unit ->
    string ->
    Flambda_kind.t ->
    t

  val compilation_unit : t -> Compilation_unit.t

  (** The compilation unit together with the recorded location of its .cmx file,
      if any (see [Compilation_unit.Found]). *)
  val found_compilation_unit : t -> Compilation_unit.Found.t

  val name : t -> string

  val name_stamp : t -> int

  val kind : t -> Flambda_kind.t

  val user_visible : t -> bool

  val export : Set.t -> importer

  (** To be called before importing from the .cmx file of
      [original_compilation_unit], read from [cmx_path] (see
      [Compilation_unit.Found]): the identifiers of that unit get the location
      recorded. *)
  val relocate_importer :
    importer ->
    original_compilation_unit:Compilation_unit.t ->
    cmx_path:Misc.filepath option ->
    unit

  val import : importer -> t -> t

  val import_and_rename : importer -> t -> t

  type stamp_state

  val export_stamp_state : unit -> stamp_state

  val restore_stamp_state : stamp_state -> unit

  val merge_stamp_state : stamp_state -> stamp_state -> stamp_state
end

module Symbol : sig
  type t = private Table_by_int_id.Id.t

  type importer

  include Container_types.S_plus_iterator with type t := t

  (* CR lmaurer: This treats the [Linkage_name.t] as a string to be prefixed
     rather than the actual linkage name. That's not really consistent with the
     way linkage names are treated elsewhere. *)
  val create : Compilation_unit.t -> Linkage_name.t -> t

  val create_wrapped : Flambda2_import.Symbol.t -> t

  val unsafe_create : Compilation_unit.t -> Linkage_name.t -> t

  val compilation_unit : t -> Compilation_unit.t

  (** See [Variable.found_compilation_unit]. *)
  val found_compilation_unit : t -> Compilation_unit.Found.t

  val for_compilation_unit : Compilation_unit.t -> t

  val linkage_name : t -> Linkage_name.t

  val linkage_name_as_string : t -> string

  val export : Set.t -> importer

  (** See [Variable.relocate_importer]. *)
  val relocate_importer :
    importer ->
    original_compilation_unit:Compilation_unit.t ->
    cmx_path:Misc.filepath option ->
    unit

  val import : importer -> t -> t

  val external_symbols_compilation_unit : unit -> Compilation_unit.t

  val as_compilation_unit_and_name : t -> (Compilation_unit.t * string) option
end

module Name : sig
  type t = private Table_by_int_id.Id.t

  include Container_types.S_plus_iterator with type t := t

  val var : Variable.t -> t

  val var_set : Variable.Set.t -> Set.t

  val var_map : 'a Variable.Map.t -> 'a Map.t

  val symbol : Symbol.t -> t

  val pattern_match :
    t -> var:(Variable.t -> 'a) -> symbol:(Symbol.t -> 'a) -> 'a
end

module Rec_info_expr : Rec_info_expr0.S with type variable = Variable.t

module Coercion :
  Coercion0.S
    with type variable = Variable.t
     and type rec_info_expr = Rec_info_expr.t

module Simple : sig
  type t = private Table_by_int_id.Id.t

  type importer

  include Container_types.S_plus_iterator with type t := t

  val name : Name.t -> t

  val var : Variable.t -> t

  val vars : Variable.t list -> t list

  val symbol : Symbol.t -> t

  val const : Const.t -> t

  val coercion : t -> Coercion.t

  val with_coercion : t -> Coercion.t -> t

  (* This does not consult the grand table of [Simple]s. *)
  val has_coercion : t -> bool

  (* CR lmaurer: Should make [name] and [const] take a [coercion] argument to be
     sure we're not dropping coercions by accident. *)
  val pattern_match :
    t ->
    name:(Name.t -> coercion:Coercion.t -> 'a) ->
    const:(Const.t -> 'a) ->
    'a

  (* [same s1 s2] returns true iff they represent the same name or const i.e.
     [same s (with_coercion s coercion)] returns true *)
  val same : t -> t -> bool

  val export : Set.t -> importer

  val import :
    importer ->
    t ->
    import_const:(Const.t -> Const.t) ->
    import_symbol:(Symbol.t -> Symbol.t) ->
    import_var:(Variable.t -> Variable.t) ->
    t
end

module Code_id : sig
  type t = private Table_by_int_id.Id.t

  type importer

  include Container_types.S with type t := t

  module Lmap : Lmap.S with type key = t

  val initialise : unit -> unit

  (** [name] is the source-level name of the function. [slot_stamp] is the stamp
      of the [Function_slot] the code was created for, if any; it is recorded
      separately from [name] so that it can be recognized (and omitted) when
      demangling. *)
  val create :
    name:string ->
    slot_stamp:int option ->
    debug:Debuginfo.t ->
    Compilation_unit.t ->
    t

  val get_compilation_unit : t -> Compilation_unit.t

  (** See [Variable.found_compilation_unit]. *)
  val get_found_compilation_unit : t -> Compilation_unit.Found.t

  val in_compilation_unit : t -> Compilation_unit.t -> bool

  val is_imported : t -> bool

  val linkage_name : t -> Linkage_name.t

  (** The name given at creation, followed by [_<slot_stamp>] if a slot stamp
      was given. *)
  val name : t -> string

  (** The mangling path of the function in the structured scheme, without
      stamps. *)
  val mangling_path : t -> Compilation_unit.t Structured_mangling.path

  (** The path naming the function as the callee of a partial application: its
      mangling path, except that the wrapper of a partial application stands for
      its own callee. *)
  val partial_application_callee :
    t -> Compilation_unit.t Structured_mangling.path

  (* The [rename] function, in addition to changing the stamp of the code ID,
     changes the compilation unit to the current one. *)
  val rename : t -> t

  val invert_map : t Map.t -> t Map.t

  val export : Set.t -> importer

  (** See [Variable.relocate_importer]. *)
  val relocate_importer :
    importer ->
    original_compilation_unit:Compilation_unit.t ->
    cmx_path:Misc.filepath option ->
    unit

  val import : importer -> t -> t

  type stamp_state

  val export_stamp_state : unit -> stamp_state

  val restore_stamp_state : stamp_state -> unit

  val merge_stamp_state : stamp_state -> stamp_state -> stamp_state
end

module Code_id_or_symbol : sig
  type t = private Table_by_int_id.Id.t

  include Container_types.S with type t := t

  module Lmap : Lmap.S with type key = t

  val create_code_id : Code_id.t -> t

  val create_symbol : Symbol.t -> t

  val compilation_unit : t -> Compilation_unit.t

  val set_of_code_id_set : Code_id.Set.t -> Set.t

  val set_of_symbol_set : Symbol.Set.t -> Set.t

  val pattern_match :
    t -> code_id:(Code_id.t -> 'a) -> symbol:(Symbol.t -> 'a) -> 'a
end

module Code_id_or_name : sig
  type t = private Table_by_int_id.Id.t

  include Container_types.S_plus_iterator with type t := t

  val datalog_column_id : ('a Map.t, t, 'a) Datalog.Column.id

  val code_id : Code_id.t -> t

  val name : Name.t -> t

  val var : Variable.t -> t

  val symbol : Symbol.t -> t

  val pattern_match :
    t ->
    code_id:(Code_id.t -> 'a) ->
    var:(Variable.t -> 'a) ->
    symbol:(Symbol.t -> 'a) ->
    'a
end

val initialise : unit -> unit

val reset : unit -> unit
