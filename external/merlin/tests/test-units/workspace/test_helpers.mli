open Merlin_workspace

val ( ^/ ) : string -> string -> string
val write_file : path:string -> string -> unit
val relative_path : root:string -> string -> string

(** [with_files files f] runs [f] in a temporary tree. Each file contains its
    path relative to the root. *)
val with_files : string list -> (root:string -> 'a) -> 'a

val print_scopes : (name:string * num_registrations:int) list -> unit

(** Like [with_files], but also passes [f] an [Io] implementation that prints
    each registration and deregistration batch. Checks that [f] leaves no
    targets registered. *)
val with_logging_io :
  string list -> (root:string -> (module Io.S) -> unit) -> unit
