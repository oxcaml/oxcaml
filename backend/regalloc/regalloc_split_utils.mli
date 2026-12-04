[@@@ocaml.warning "+a-30-40-41-42"]

val split_live_ranges : bool Regalloc_utils.Param.t

val split_more_destruction_points : bool Regalloc_utils.Param.t

val split_around_loops : bool Regalloc_utils.Param.t

val split_rematerialize : bool Regalloc_utils.Param.t

(** Number of planning rounds during which a rematerialization can introduce
    uses of its arguments at block entry (cf. [Regalloc_split_state.make]). It
    bounds the length of a chain of rematerializations built that way. *)
val split_rematerialize_depth : int Regalloc_utils.Param.t

val indent : unit -> unit

val dedent : unit -> unit

val log : ?no_eol:unit -> ('a, Format.formatter, unit) format -> 'a

val log_dominance_frontier : Cfg.t -> Cfg_dominators.t -> unit

val log_dominator_tree : Cfg_dominators.dominator_tree -> unit

val log_dominator_forest : Cfg_dominators.dominator_tree list -> unit

val log_substitution : Regalloc_substitution.t -> unit

val log_substitutions : Regalloc_substitution.map -> unit

val log_stack_subst : Regalloc_substitution.t -> unit

val live_before_block : Cfg_with_infos.t -> Label.t -> Reg.Set.t

val live_at_block_beginning : Cfg_with_infos.t -> Label.t -> Reg.Set.t

type destruction_kind =
  | Destruction_on_all_paths
  | Destruction_only_on_exceptional_path

val equal_destruction_kind : destruction_kind -> destruction_kind -> bool

val destruction_point_at_end : Cfg.basic_block -> destruction_kind option

type definition_kind =
  | Reload
  | Rematerialize of Regalloc_utils.Instruction.t

(** Supported operation shapes for rematerialization: constants, immutable
    non-atomic loads, and selected immediate integer operations. Callers must
    separately check that the instruction has exactly one result, that its
    operand values are available and unchanged, and placement is safe. *)
val is_rematerializable_shape : Cfg.basic Cfg.instruction -> bool

module Uses : sig
  type source =
    | Rematerializable of Regalloc_utils.Instruction.t
        (** Single-result instruction accepted by [is_rematerializable_shape],
            valid until the split pass renames registers in place. *)
    | Move of Reg.t
    | Other

  val format_source : Format.formatter -> source -> unit

  type set =
    | At_most_once of { source : source }
    | Maybe_more_than_once

  val format_set : Format.formatter -> set -> unit

  type t = set Reg.Tbl.t

  val format : Format.formatter -> t -> unit

  (** Sources are classified only when [split_rematerialize] is enabled;
      otherwise every [At_most_once] entry has [source = Other]. *)
  val compute : Cfg_with_infos.t -> set Reg.Tbl.t
end

(** Forward "must" analysis: the registers assigned on every path from the
    function entry to the beginning of a block. The results of a terminator are
    not defined on its exceptional successor. *)
module Definitely_defined : sig
  type t

  val compute : Cfg_with_infos.t -> t

  (** [mem t label reg] is [true] iff [reg] is assigned on every path from the
      entry of the function to the beginning of block [label]. Registers with a
      known location are never members. *)
  val mem : t -> Label.t -> Reg.t -> bool
end

(** [at_most_once_in uses available reg] is [true] iff [reg] is set at most once
    and is a member of [available]. *)
val at_most_once_in : Uses.t -> Reg.Set.t -> Reg.t -> bool

(** [try_rematerialize uses ~is_arg_ok ~is_available reg] returns the
    instruction [reg] can be rematerialized as a copy of, if any: the
    [Rematerializable] source reached from [reg] by following moves between
    registers set at most once. [is_available] has to hold for the result of the
    source, and [is_arg_ok] for each of its arguments. The returned instruction
    has fresh [arg] and [res] arrays, and the [id] of the source (which
    identifies it to the validator). *)
val try_rematerialize :
  Uses.t ->
  is_arg_ok:(Reg.t -> bool) ->
  is_available:(Reg.t -> bool) ->
  Reg.t ->
  Regalloc_utils.Instruction.t option
