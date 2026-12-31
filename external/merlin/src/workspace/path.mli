(** A single nonempty path component, including [.] and [..]. *)
module Part : sig
  type t

  (** @raise Invalid_argument for an empty name or one containing '/' or NUL. *)
  val of_string : string -> t

  val to_string : t -> string
  val compare : t -> t -> int
  val equal : t -> t -> bool

  (** The substring after the last dot, if any, even for a leading dot. *)
  val extension : t -> string option
end

(** An absolute path normalized to contain no [.] or [..]. Symlinks are not
    resolved. *)
type t

(** Relative paths, including the empty path, are resolved against [cwd],
    which defaults to the current working directory. Paths cannot contain NUL. *)
val of_string : ?cwd:t -> string -> t

val to_string : t -> string
val compare : t -> t -> int
val equal : t -> t -> bool
val pp : Format.formatter -> t -> unit

val dirname : t -> t
val basename : t -> Part.t
val concat : t -> file_name:Part.t -> t
