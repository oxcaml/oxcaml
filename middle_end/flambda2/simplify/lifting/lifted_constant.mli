(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2021 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Description of a group of statically-allocated values discovered during
    simplification.

    The name of this module is unfortunately slightly misleading: these
    statically-allocated values may be inconstant in the sense that they may
    require initialisation at runtime before they can be read from. *)

module Definition : sig
  type descr = private
    | Code of Code_id.t
    | Set_of_closures of
        { typing_env : Typing_env.t;
          closure_symbols_with_types :
            (Symbol.t * Flambda2_types.t) Function_slot.Lmap.t;
          symbol_projections : Symbol_projection.t Variable.Map.t
        }
    | Block_like of
        { symbol : Symbol.t;
          typing_env : Typing_env.t;
          ty : Flambda2_types.t;
          symbol_projections : Symbol_projection.t Variable.Map.t
        }

  type t

  val print_descr : Format.formatter -> descr -> unit

  val descr : t -> descr

  val defining_expr : t -> Rebuilt_static_const.t

  val typing_env : t -> Typing_env.t option

  val code : Code_id.t -> Rebuilt_static_const.t -> t

  val set_of_closures :
    Typing_env.t ->
    closure_symbols_with_types:
      (Symbol.t * Flambda2_types.t) Function_slot.Lmap.t ->
    symbol_projections:Symbol_projection.t Variable.Map.t ->
    Rebuilt_static_const.t ->
    t

  val block_like :
    Typing_env.t ->
    Symbol.t ->
    Flambda2_types.t ->
    symbol_projections:Symbol_projection.t Variable.Map.t ->
    Rebuilt_static_const.t ->
    t

  val bound_static : t -> Bound_static.t

  val free_names : t -> Name_occurrences.t

  val symbol_projections : t -> Symbol_projection.t Variable.Map.t

  (** Replace dead code by [Deleted_code], retaining the code ID binding. *)
  val make_code_deleted_unless_live : live_code_ids:Code_id.Set.t -> t -> t
end

type t

val print : Format.formatter -> t -> unit

(** The creation functions take the types of symbols to avoid re-inferring them.
*)
val create_block_like :
  Symbol.t ->
  symbol_projections:Symbol_projection.t Variable.Map.t ->
  Rebuilt_static_const.t ->
  Typing_env.t ->
  Flambda2_types.t ->
  t

val create_set_of_closures :
  Typing_env.t ->
  closure_symbols_with_types:(Symbol.t * Flambda2_types.t) Function_slot.Lmap.t ->
  symbol_projections:Symbol_projection.t Variable.Map.t ->
  Rebuilt_static_const.t ->
  t

val create_code : Code_id.t -> Rebuilt_static_const.t -> t

val create_from_definitions : Definition.t list -> t

val definitions : t -> Definition.t list

val bound_static : t -> Bound_static.t

val defining_exprs : t -> Rebuilt_static_const.Group.t

val remove_unused_value_slots :
  find_code_metadata:(Code_id.t -> Code_metadata.t) ->
  used_value_slots:Name_occurrences.t ->
  t ->
  t

val types_of_symbols : t -> (Typing_env.t * Flambda2_types.t) Symbol.Map.t

val symbol_projections : t -> Symbol_projection.t Variable.Map.t

val is_fully_static : t -> bool

val all_defined_symbols : t -> Symbol.Set.t

val free_names_of_defining_exprs : t -> Name_occurrences.t

val free_names : t -> Name_occurrences.t

val apply_projection : t -> Symbol_projection.t -> Simple.t option

module Set : sig
  type elt = t

  type t

  val print : Format.formatter -> t -> unit

  val empty : t

  val mem : elt -> t -> bool

  val add : elt -> t -> t

  val fold : (elt -> 'acc -> 'acc) -> t -> 'acc -> 'acc

  val inter : t -> t -> t

  val diff : t -> t -> t

  val elements : t -> elt list
end
