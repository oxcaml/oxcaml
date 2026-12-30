(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2019 OCamlPro SAS                                    *)
(*   Copyright 2014--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Classification of application expressions. *)

module Function_call : sig
  type t = private
    | Direct of Code_id.t
        (** The [code_id] uniquely determines the function symbol that must be
            called. *)
    | Indirect_unknown_arity
    | Indirect_known_arity of Code_id.Set.t Or_unknown.t
        (** If a [Code_id.Set.t] is provided, only the provided functions (or a
            simplified version thereof) can be called, but we don't statically
            know which. *)

  val indirect_known_arity : code_ids:Code_id.Set.t Or_unknown.t -> t
end

module Method_kind : sig
  type t =
    | Self
    | Public
    | Cached

  val from_lambda : Lambda.meth_kind -> t

  val to_lambda : t -> Lambda.meth_kind
end

(* CR mshinwell: consider refactoring [Call_kind] so that there wouldn't be a
   separate callee field for cases like this. *)

(** Algebraic effect operations. The corresponding [Apply_expr] will have the
    callee set to [None] and an empty argument list for these. This is done to
    ensure there is no confusion between the different [Simple]s. *)
module Effect : sig
  type t = private
    | Perform of { eff : Simple.t }
    | Perform_handled of
        { handler : Simple.t;
          op : Simple.t
        }
    | Reperform of
        { eff : Simple.t;
          cont : Simple.t;
          last_fiber : Simple.t
        }
    | Reperform_handled of
        { handler : Simple.t;
          op : Simple.t;
          cont : Simple.t;
          last_fiber : Simple.t
        }
    | With_stack of
        { valuec : Simple.t;
          exnc : Simple.t;
          effc : Simple.t;
          f : Simple.t;
          arg : Simple.t
        }
    | With_stack_preemptible of
        { valuec : Simple.t;
          exnc : Simple.t;
          effc : Simple.t;
          handle_tick : Simple.t;
          f : Simple.t;
          arg : Simple.t
        }
    | With_stack_handled of
        { valuec : Simple.t;
          exnc : Simple.t;
          effc : Simple.t;
          f : Simple.t;
          arg : Simple.t
        }
    | With_stack_preemptible_handled of
        { valuec : Simple.t;
          exnc : Simple.t;
          effc : Simple.t;
          handle_tick : Simple.t;
          f : Simple.t;
          arg : Simple.t
        }
    | Continue of
        { cont : Simple.t;
          value : Simple.t
        }
    | Discontinue of
        { cont : Simple.t;
          exn : Simple.t
        }
    | Discontinue_with_backtrace of
        { cont : Simple.t;
          exn : Simple.t;
          bt : Simple.t
        }

  include Contains_names.S with type t := t

  val perform : eff:Simple.t -> t

  val perform_handled : handler:Simple.t -> op:Simple.t -> t

  val reperform : eff:Simple.t -> cont:Simple.t -> last_fiber:Simple.t -> t

  val reperform_handled :
    handler:Simple.t -> op:Simple.t -> cont:Simple.t -> last_fiber:Simple.t -> t

  val with_stack :
    valuec:Simple.t ->
    exnc:Simple.t ->
    effc:Simple.t ->
    f:Simple.t ->
    arg:Simple.t ->
    t

  val with_stack_preemptible :
    valuec:Simple.t ->
    exnc:Simple.t ->
    effc:Simple.t ->
    handle_tick:Simple.t ->
    f:Simple.t ->
    arg:Simple.t ->
    t

  val with_stack_handled :
    valuec:Simple.t ->
    exnc:Simple.t ->
    effc:Simple.t ->
    f:Simple.t ->
    arg:Simple.t ->
    t

  val with_stack_preemptible_handled :
    valuec:Simple.t ->
    exnc:Simple.t ->
    effc:Simple.t ->
    handle_tick:Simple.t ->
    f:Simple.t ->
    arg:Simple.t ->
    t

  val continue : cont:Simple.t -> value:Simple.t -> t

  val discontinue : cont:Simple.t -> exn:Simple.t -> t

  val discontinue_with_backtrace :
    cont:Simple.t -> exn:Simple.t -> bt:Simple.t -> t
end

(* The allocation mode corresponds to the type of the function that is called:
   if the function has return mode [Heap], then the alloc_mode is [Heap] as
   well; if the function has return mode [Local], then the alloc_mode is [Local
   {region}] where the result must be allocated in the region [region]. Note
   that even if the result does not need to be allocated (as in [unit -> unit @
   local]), the function is still permitted to allocate in [region] in that
   case. *)

(** Whether an application expression corresponds to an OCaml function
    invocation, an OCaml method invocation, or an external call. *)
type t = private
  | Function of { function_call : Function_call.t }
  | Method of
      { kind : Method_kind.t;
        obj : Simple.t
      }
  | C_call of
      { needs_caml_c_call : bool;
        is_c_builtin : bool;
        effects : Effects.t;
        coeffects : Coeffects.t;
        fat_ptr_arg_starts : int list
            (** Indices into unarized argument list at which fat-pointer pairs
                (base, byte offset) begin; each pair is passed to C as a single
                raw pointer (base + offset), computed at the call site. *)
      }
  | Effect of Effect.t

include Expr_std.S with type t := t

include Contains_ids.S with type t := t

val direct_function_call : Code_id.t -> t

val indirect_function_call_unknown_arity : t

val indirect_function_call_known_arity :
  code_ids:Code_id.Set.t Or_unknown.t -> t

val method_call : Method_kind.t -> obj:Simple.t -> t

val c_call :
  needs_caml_c_call:bool ->
  is_c_builtin:bool ->
  effects:Effects.t ->
  coeffects:Coeffects.t ->
  fat_ptr_arg_starts:int list ->
  t

val effect_ : Effect.t -> t
