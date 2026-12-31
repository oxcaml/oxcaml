(** An interface that supplies all disk IO operations that Merlin or OCamlLSP needs.

    When a file or directory is accessed for the first time, it is registered with the
    backend. Upon registration, the backend should make the file readily available. Once
    the file/directory is registered, subsequent reads should be fast, as the backend will
    fetch the file to local disk in the background. (Accessing a directory just means
    listing the files within it, not reading their contents.)

    A file/directory registration gets associated with a "scope". A file/directory gets
    unregistered when a scope is "released" (unless another scope has registered the same
    file/directory). There can be multiple scopes active at once, and which one a
    file/directory gets registered with depends on the following priority:
    1. When a [Scope.Typer.t] is active (via [Scope.with_typer]), all [.cmi]s are
       registered within it. When a [.cmi] is registered, all other [.cmi]s in the same
       directory are also registered.
    2. Otherwise, register the file or directory in the active persistent scope (via
       with_persistent or with_query).
    3. If there is no persistent scope, count the read as stray and register it in the
       stray scope.

    Active scopes are per systhread: [Scope.with_*] only affects reads on the calling
    thread, so [f] must not yield to other fibers on the same thread. A typer scope may be
    active on only one thread at a time; a persistent scope may be active on several. *)
module type S = sig
  module Scope : sig
    (** Typer scopes are intended to be used for reading [.cmi] files during typing. *)
    module Typer : sig
      type t

      (** Registers nothing. *)
      val create :
        name:string -> visible_dirs:string list -> hidden_dirs:string list -> t

      (** Deregisters everything. If the scope is active, this is deferred until it isn't.
          Release is final: the scope can still be made active, but then everything it
          registers is deregistered once it stops being active. *)
      val release : t -> unit

      (** The number of registrations associated with this scope. *)
      val num_registrations : t -> int
    end

    (** Persistent scopes keep their registrations until explicitly released. *)
    module Persistent : sig
      type t

      (** Registers nothing. *)
      val create : name:string -> t

      (** A persistent scope that should never get released. *)
      val global : unit -> t

      (** Deregisters everything. If the scope is active, this is deferred until it isn't.
          Release is final: the scope can still be made active, but then everything it
          registers is deregistered once it stops being active. *)
      val release : t -> unit
    end

    (** [with_persistent t f] makes [t] active for [f], temporarily replacing any
        enclosing persistent scope. It does not release [t]. *)
    val with_persistent : Persistent.t -> (unit -> 'a) -> 'a

    (** [with_query ~name f] reuses the active persistent scope. If there is none, it
        creates a fresh one and releases it after [f] finishes. *)
    val with_query : name:string -> (unit -> 'a) -> 'a

    (** [with_typer t f] runs [f] with [t] active. It does not release the scope upon
        completion.

        This also registers the following, if they're not already registered:
        - All cmi files in the visible dependencies.
        - All directories in both the visible and hidden dependencies. *)
    val with_typer : Typer.t -> (unit -> 'a) -> 'a

    module Stray : sig
      val num_stray_reads : unit -> int

      (** Descriptions of the 50 first stray reads, in read order. *)
      val first_stray_reads : unit -> string list

      val release_stray : unit -> unit
    end

    (** The name of each unreleased scope, along with the number of registrations
        associated with that scope. *)
    val live_scopes : unit -> (name:string * num_registrations:int) list

    (** Like [live_scopes], but only the scopes that no thread is using. *)
    val leaked_scopes : unit -> (name:string * num_registrations:int) list
  end

  (** [None] if the path is a directory or the file is missing or unavailable. *)
  val file_stats : string -> Stats.t option

  (** Whether [file_stats] returns [Some _]. *)
  val file_exists : string -> bool

  (** @raise Sys_error if the path is a directory or the file is missing or unavailable. *)
  val open_in_bin : string -> In_channel.t

  (** @raise Sys_error if the path is a directory or the file is missing or unavailable. *)
  val read_file : string -> string

  (** @raise Sys_error if the path is a directory or the file is missing or unavailable. *)
  val digest : string -> Stdlib.Digest.t

  (** [local_path path] materializes the workspace file [path] to disk at a location where
      Merlin can read it. It returns the path to the materialized file, which isn't
      necessarily the same as [path]. Returns [None] if the path is a directory or the
      file is missing or unavailable. *)
  val local_path : string -> string option

  (** [true] iff the file is already registered in an active scope. *)
  val is_file_covered : string -> bool

  (** [dir_entries ~all_files dir] gives names of the files/directories in [dir].

      If [all_files] is [false] (default), only files with extensions/names commonnly used
      by Merlin are included. *)
  val dir_entries : ?all_files:bool -> string -> string list

  val dir_stats : string -> Stats.t option

  (** The absolute path of [dir] with no symlinks, [.] or [..], like [realpath]. [None] if
      there is no directory at the path. *)
  val dir_realpath : string -> string option

  (** [true] iff the directory is already registered in an active scope. *)
  val is_dir_covered : string -> bool

  (** The root of the Dune workspace containing [containing], like [dune root]. *)
  val dune_workspace_root : containing:string -> (Path.t, exn) Result.t

  (** Whether this module has been used yet. *)
  val has_been_used : unit -> bool
end

module type Dispatch = sig
  include S

  (** Replaces the current implementation with a new one. This is useful for dynamically
      setting a backend.

      @raise if the current implementation [has_been_used]. *)
  val set_implementation : (module S) -> unit
end

module type Io = sig
  module type S = S
  module type Dispatch = Dispatch

  (** Create an [Io.S] instance where all disk IO operations go through [B]. *)
  module Make (_ : Backend.S) : S

  module Dispatch (_ : S) () : Dispatch

  (** The [Io.S] implementation that Merlin should use. By default, it uses [Local_disk]
      as its backend. *)
  include Dispatch
end
