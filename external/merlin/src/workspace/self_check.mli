(** This file adds instrumentation that is used for assertions. It is intended
    to be used in tests. Specifically, it does the following:
    - Checks that no target is registered twice.
    - Checks that no token is deregistered twice.
    - Checks that no token is re-used after being deregistered.
    - Checks that all reads happen within a scope.
    - Checks that all scopes are released.
    - Emits markers that allow strace to know whether filesystem accesses happen
      through the Io module. *)

module Checked_backend (_ : Backend.S) : sig
  include Backend.S

  val target : 'kind token -> 'kind Target.t
  val live_targets : unit -> Target.Packed.t list
end

module Marker : sig
  type t = Start | Enter | Leave | Passed | Failed

  (** [of_call path] parses a marker that was emitted. [path] should come from
      the argument of an [access] syscall. *)
  val of_call : string -> t option
end

(** [enable_if_requested] enables the checks if [MERLIN_WORKSPACE_CHECK] is set. *)
val enable_if_requested : unit -> unit

type error =
  { num_stray_reads : int;
    first_stray_reads : string list;
    leaked_scopes : (name:string * num_registrations:int) list
  }

val check : (module Io.S) -> (unit, error) result

(** [report ()] should be called before the process exits. If the checks are
    enabled, it reports any stray reads or un-released scopes. *)
val report : unit -> unit
