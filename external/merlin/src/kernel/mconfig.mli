open Std

(** {1 OCaml commandline parsing} *)

type ocaml =
  { include_dirs : Clflags.include_dir list;
    hidden_dirs : Clflags.include_dir list;
    no_std_include : bool;
    unsafe : bool;
    classic : bool;
    principal : bool;
    real_paths : bool;
    threads : [ `None | `Threads | `Vmthreads ];
    recursive_types : bool;
    strict_sequence : bool;
    allow_laws : bool;
    applicative_functors : bool;
    nopervasives : bool;
    strict_formats : bool;
    syntax_quotations : bool;
    scope_args : Clflags.scope_arg list;
    ppx : string with_workdir list;
    pp : string with_workdir option;
    warnings : Warnings.state;
    cmi_file : string option;
    parameters : string list;
    as_parameter : bool;
    as_argument_for : string option;
    zero_alloc_check : Zero_alloc_annotations.Check.t;
    zero_alloc_assert : Zero_alloc_annotations.Assert.t;
    infer_with_bounds : bool;
    kind_verbosity : int;
    ikinds : bool
  }

val dump_ocaml : ocaml -> json

(** {1 Merlin high-level settings} *)

type merlin =
  { build_path : string list;
    source_path : string list;
    hidden_build_path : string list;
    hidden_source_path : string list;
    cmi_path : string list;
    cmt_path : string list;
    index_files : string list;
    extensions : string list;
    suffixes : (string * string) list;
    stdlib : string option;
    source_root : string option;
    unit_name : string option;
    unit_name_for : string String.Map.t;
    wrapping_prefix : string option;
    reader : string list;
    protocol : [ `Json | `Sexp ];
    log_file : string option;
    log_sections : string list;
    config_path : string option;
    use_ppx_cache : bool;
    exclude_query_dir : bool;
    flags_to_apply : string list with_workdir list;
    flags_applied : string list with_workdir list;
    failures : string list;
    extension_to_reader : (string * string) list;
    cache_lifespan : int
  }

val dump_merlin : merlin -> json

(** {1 Some flags affecting queries} *)

module Verbosity : sig
  type t = Smart | Lvl of int

  (** the default value for verbosity, i.e., [Lvl 0] *)
  val default : t

  (** @raise Invalid_argument if the given string isn't ["smart"] or [int] *)
  val of_string : string -> t

  (** [to_int t] returns [for_smart] if [t] is [Smart], returns [v] if [t] is [Lvl v] *)
  val to_int : t -> for_smart:int -> int
end

type query =
  { filename : string;
    directory : string;
    printer_width : int;
    verbosity : Verbosity.t
  }

(** {1 Main configuration} *)

type t = { ocaml : ocaml; merlin : merlin; query : query }

val initial : t

val dump : t -> json

val merge_merlin_config :
  Mconfig_dot.config ->
  merlin ->
  failures:string list ->
  config_path:string ->
  merlin

val get_external_config :
  config_scope:Merlin_workspace.Io.Scope.Persistent.t -> string -> t -> t

val normalize : t -> t

val is_normalized : t -> bool

val parse_arguments :
  wd:string ->
  warning:(string -> unit) ->
  'a Marg.spec list ->
  string list ->
  t ->
  'a ->
  t * 'a

val flags_for_completion : unit -> string list

val document_arguments : out_channel -> unit

(** {1 Computing project paths} *)

val source_path : t -> string list

val hidden_source_path : t -> string list

val build_path : t -> string list

val hidden_build_path : t -> string list

val cmt_path : t -> string list

val global_modules : ?include_current:bool -> t -> string list

(** {1 Accessors for other information} *)

val filename : t -> string

val unitname : t -> string
