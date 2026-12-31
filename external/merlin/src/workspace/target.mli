module Filter : sig
  (** A [Filter.t] represents a subset of files within a directory (non-recursively). *)
  type t =
    | All
    | Matching of
        { extensions : string list
        (** Match any file whose extension is in this list. (i.e. the name matches the
            glob "*.<extension>") *)
        ; names : Path.Part.t list (** Match any file whose name is in this list. *)
        }

  (** [merlin_files] is a filter for all the file types that Merlin cares about. *)
  val merlin_files : t

  val compare : t -> t -> int

  val pp : Format.formatter -> t -> unit

  val matches : t -> file_name:Path.Part.t -> bool
end

type file = private File_kind
type files_in = private Files_in_kind
type listing = private Listing_kind

(** A [Target.t] represents a piece of data that Merlin may request from the backend. *)
type 'kind t =
  | File : Path.t -> file t (** Request the contents of a specific file. *)
  | Files_in :
      { dir : Path.t
      ; filter : Filter.t
      }
      -> files_in t
  (** Request the contents of all files in a directory (non-recursively) whose name
      matches the given filter. *)
  | Listing :
      { dir : Path.t
      ; filter : Filter.t
      }
      -> listing t
  (** Request the names of all files in a directory (non-recursively) whose name matches
      the given filter. *)

val pp : Format.formatter -> _ t -> unit

module Packed : sig
  type 'kind target := 'kind t
  type t = T : _ target -> t

  val pp : Format.formatter -> t -> unit
end
