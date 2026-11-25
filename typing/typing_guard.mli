(** Guards of suspended constraints.

    A guard is held by suspended constraints that may update variables after
    they are generalized. It is {e live} until its last hold is released, then
    released forever. To pass a hold on, acquire before releasing.

    A variable is live while one of its guards is (see {!Set}). A live
    generalizable variable is {e partially generalized}: it is kept in its
    pool. A guard records the variables it guards (see {!add_var}): once it is
    released, the pools of those that are no longer live are swept, which
    generalizes them. *)

type t

(** Acquires and releases are logged, see {!With_backtracking}. *)
include With_backtracking.S
(** @inline *)

(** Never live. [acquire] and [release] do nothing on it. *)
val none : t

(** [create ()] is live with no holds. Acquire it (e.g. by suspending a
    constraint with it) before generalizing what it guards: a guard that is
    never held is never released. *)
val create : unit -> t

(** @raise Fatal_error if released. *)
val acquire : t -> unit

(** @raise Fatal_error if not held. *)
val release : t -> unit

val is_live : t -> bool

(** [Mode.packed_var]. *)
module Var : Defined_later.Type.S

(** [add_var t v] records that [t] guards [v], if [t] is live. Releasing [t]
    calls [release_var v]. *)
val add_var : t -> Var.t -> unit

(** [Btype.release_var]. *)
val release_var_later : (Var.t -> unit) Defined_later.Fun.t

module Set : sig
  type guard := t

  type t

  val empty : t

  (** Whether no guard, even a released one, was added. *)
  val is_empty : t -> bool

  val mem : guard -> t -> bool

  (** Also forgets released guards. *)
  val add : guard -> t -> t

  val is_live : t -> bool

  val iter_live : (guard -> unit) -> t -> unit
end
