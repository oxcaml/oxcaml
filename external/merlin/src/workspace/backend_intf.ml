module type S = sig
  (** A backend provides the files and directory listings that Merlin reads. [Local_disk]
      uses the local filesystem directly. Another backend might download build artifacts
      from a remote service. *)

  (** An [Artifact.t] is a handle for a single file. It must remain valid until the token
      associated with it is deregistered. *)
  module Artifact : sig
    type t

    (** Fetches the [Stats.t] for the file. Returns [None] if the file doesn't exist. *)
    val stats : t -> Stats.t option

    (** Returns a path on local disk where the file has been materialized. Returns [None]
        if the file doesn't exist.

        The path remains valid until the token associated with this artifact is
        deregistered. *)
    val local_path : t -> Path.t option
  end

  (** A [Dir_artifacts.t] is a handle for all files within a directory matching a certain
      filter. It must remain valid until the token associated with it is deregistered. *)
  module Dir_artifacts : sig
    type t

    (** [find dir_artifacts ~file_name] returns an [Artifact.t] for the file in the
        directory named [file_name]. *)
    val find : t -> file_name:Path.Part.t -> Artifact.t
  end

  (** A [Listing.t] is a handle for a single directory. It must remain valid until the
      token associated with it is deregistered. *)
  module Listing : sig
    type t

    (** Fetches all entries in the directory (that match the filter of the associated
        target). *)
    val names : t -> Path.Part.t list

    (** Fetches the [Stats.t] for the directory. Returns [None] if the directory doesn't
        exist. *)
    val stats : t -> Stats.t option

    (** Fetches the directory's real path with symlinks resolved. If it is a virtual
        directory, then the path is where the directory would exist on disk if it weren't
        virtual. (Note that this is very different from [Artifact.local_path] - there are
        no promises about the directory being materialized to this path.) *)
    val realpath : t -> Path.t option
  end

  (** A [token] identifies a registration. *)
  type _ token = private
    | File : Artifact.t -> Target.file token
    | Files_in : Dir_artifacts.t -> Target.files_in token
    | Listing : Listing.t -> Target.listing token

  (** [register targets] registers each target with the backend. This function should
      block until all targets have been fetched by the backend. Once a target has been
      registered, it should be kept up to date in the background so that
      [Artifact]/[Dir_artifacts]/[Listing] return results based on the latest
      locally-available version without blocking on a fetch.

      Returns one token per target, in input order. *)
  val register : 'kind Target.t list -> 'kind token list

  (** [deregister tokens] deregisters the tokens in [tokens]. This means that their
      associated [Artifact]/[Dir_artifacts]/[Listing]s no longer need to be kept
      up-to-date. Any functions called on them after deregistration have undefined
      behavior. *)
  val deregister : 'kind token list -> unit

  (** Like [dune root] for the path [containing]. *)

  (** [dune_workspace_root ~containing] returns the root path of the dune workspace
      containing [containing], if there is one (similar to the command [dune root]). *)
  val dune_workspace_root : containing:Path.t -> (Path.t, exn) Result.t
end

module type Backend = sig
  module type S = S
end
