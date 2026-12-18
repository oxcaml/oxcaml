[@@@ocaml.warning "+a-40-41-42"]

(** Analyses related to the insertion of [Poll] operations. *)

(** Insert polls on loop back edges. Function entries are handled separately
    (see [requires_prologue_poll]). *)
val instrument_fundecl :
  future_funcnames:Misc.Stdlib.String.Set.t ->
  Cfg_with_layout.t ->
  Cfg_with_layout.t

(** Earlier passes ([Cfg_selectgen] or [Cfg_of_ssa]) insert a prologue poll
    themselves. This lets them decide whether to keep it. We need one if there's
    a (potentially) recursive tail call not going through an alloc/poll other
    than [optimistic_prologue_poll_instr_id]. *)
val requires_prologue_poll :
  future_funcnames:Misc.Stdlib.String.Set.t ->
  fun_name:string ->
  optimistic_prologue_poll_instr_id:InstructionId.t ->
  Cfg.t ->
  bool
