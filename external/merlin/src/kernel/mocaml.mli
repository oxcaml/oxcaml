(* An instance of load path, environment cache & btype unification log  *)
type typer_state

val new_state : Mconfig.t -> typer_state

val with_state : typer_state -> (unit -> 'a) -> 'a

(** Deregisters everything the state registered. If the state is used again later, it
    registers what it needs again. *)
val release_state : typer_state -> unit

val is_current_state : typer_state -> bool

(* Build settings *)
val setup_reader_config : Mconfig.t -> unit
val setup_typer_config : Mconfig.t -> unit

(* Replace Outcome printer *)
val default_printer :
  Format.formatter -> Extend_protocol.Reader.outcometree -> unit

val with_printer :
  (Format.formatter -> Extend_protocol.Reader.outcometree -> unit) ->
  (unit -> 'a) ->
  'a

(* Clear caches, remove all items *)
val clear_caches : unit -> unit

(* Flush caches, remove outdated items *)
val flush_caches : ?older_than:float -> unit -> unit
