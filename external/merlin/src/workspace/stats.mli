(** The results of a unix [stat] call that Merlin cares about for detecting whether a
    file/directory has changed. *)
type t =
  { mtime : float;  (** seconds since the epoch *)
    size : int64;  (** in bytes *)
    inode : int;
    device : int
  }

val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit
val of_unix : Unix.LargeFile.stats -> t
