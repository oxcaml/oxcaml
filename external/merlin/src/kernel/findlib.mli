(** Findlib package lookups, performed by running the [ocamlfind] executable
    found on [PATH]. Successful [ocamlfind] invocations are memoized per [dir],
    the directory of the .merlin file being read. *)

module Config : sig
  (** Which findlib installation to query. *)
  type t =
    { conf : string option;  (** Path to [findlib.conf]. *)
      path : string list;
          (** Package search path. When non-empty it replaces the [OCAMLPATH]
            environment variable. *)
      toolchain : string option
    }

  val default : t
end

type 'a result := ('a, string) Stdlib.result

module Package : sig
  type t =
    { name : string;
      directory : string;
      ppx : string option;  (** The [ppx] META property, unresolved. *)
      ppxopt : (string * string list) list
          (** The [ppxopt] META property, parsed into (ppx package, options)
            pairs. Options are unresolved. *)
    }
end

(** [query ~dir ~config packages] returns the direct and indirect dependencies
    of [packages] (including [packages] themselves), deepest dependency first.
    [ocamlfind] is not run when [packages] is empty. See the top of this file
    for a description of [dir]. *)
val query :
  dir:string -> config:Config.t -> string list -> Package.t list result

(** [None] when the package is not installed. See the top of this file for a
    description of [dir]. *)
val package_directory :
  dir:string -> config:Config.t -> string -> string option result

(** The directory of the OCaml standard library, as reported by
    [ocamlfind printconf stdlib]. See the top of this file for a description of
    [dir]. *)
val ocaml_stdlib : dir:string -> config:Config.t -> string result

(** Resolves findlib's path notations, like [+] and [@]. See the top of this
    file for a description of [dir]. *)
val resolve_path :
  dir:string -> config:Config.t -> base:string -> string -> string result

(** Delete all entries in the cache that were last accessed more than
    [older_than] seconds ago. Does nothing if [older_than] is [None]. *)
val flush : ?older_than:float -> unit -> unit
