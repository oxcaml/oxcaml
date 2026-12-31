(** An instance of [t] represents the identity of the contents of a file path.
    Use this to quickly detect if a file has changed.
    (Detection is done by checking some fields from stat syscall,
    it can be tricked but should behave well in regular cases).
    FIXME: precision of mtime is still the second?!
*)
type t

(** Returns true iff the heuristic determines that the file contents has not
    changed. *)
val check : t -> t -> bool

(** Whether the path should be treated as a file or directory. This affects how the path
    is registered (see [Merlin_workspace.Io]). *)
type kind = File | Directory

(** [file_id filename] computes an id for the current contents of [filename].
    Returns a generic id, if the id can't be computed. *)
val get : kind:kind -> string -> t

(** Same as [get], but returns an error, if the id can't be computed. *)
val get_res : kind:kind -> string -> (t, string) Result.t

(** Whether [get] would register nothing because the path is already registered (see
    [Merlin_workspace.Io]). *)
val is_covered : kind:kind -> string -> bool

val with_cache : (unit -> 'a) -> 'a
