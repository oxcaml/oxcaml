(** A scope is used to collect together registrations made with the backend,
   which can then be deregistered together by releasing the scope. Scopes avoid
   making duplicate registrations, even between scopes (provided the scopes come
   from the same instantiation of the [Make] functor). Scopes are also
   thread-safe (but not fiber-safe!). *)

module Make (B : Backend.S) : sig
  type t

  val create : name:string -> t
  val name : t -> string

  (** [release t] deregisters each target that no other scope holds.
      Wait until no one is using [t] or its handles before releasing it.

      @raise Failure if [t] was already released. *)
  val release : t -> unit

  (** Number of distinct targets in the scope. A [Files_in] or [Listing]
      target counts once, regardless of how many files match. *)
  val num_registrations : t -> int

  (** All unreleased scopes, in creation order. *)
  val live : unit -> t list

  (* XCR lstevenson: why are there 3 add functions, instead of just one that
     takes a packed target? *)

  (** [B.register] takes targets of a single kind, so there's one [add_*]
      function per kind. Each call ignores duplicates and registers all new
      targets in one batch. Adding to a released scope raises [Failure]. *)

  (** File contents, by path. *)
  val add_files : t -> Path.t list -> unit

  (** Contents of matching files in each directory. *)
  val add_files_in : t -> Path.t list -> filter:Target.Filter.t -> unit

  (** Names of matching files in each directory. *)
  val add_listings : t -> Path.t list -> filter:Target.Filter.t -> unit

  (** The [find_*] functions return a handle if the scope covers the file or
      listing, even if the file or directory doesn't exist. Handles remain
      valid until [release]. *)

  val find_file : t -> Path.t -> B.Artifact.t option

  (** A file is covered if [add_files] included its path or [add_files_in]
      included its parent directory with a filter matching its name. *)
  val covers_file : t -> Path.t -> bool

  val find_listing : t -> Path.t -> filter:Target.Filter.t -> B.Listing.t option

  (** A listing is covered if both the directory and the filter match
      a call to [add_listings] exactly. *)
  val covers_listing : t -> Path.t -> filter:Target.Filter.t -> bool
end
