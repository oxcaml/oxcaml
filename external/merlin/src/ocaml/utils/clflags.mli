type profile_column = [ `Time | `Alloc | `Counters ]
type shape_format = Old_merlin | Debugging_shapes
type include_dir =
  { path : string;
    cmx_guaranteed : bool;
  }

(** {0 OCaml compiler compatible command-line parameters}

    For compatibility with typechecker.
    Argument parsing / build environment construction happens elsewhere.
*)

(** {1 Relevant settings}
    Parameters from OCaml compiler which affect Merlin behavior. *)
val cmi_file             : string option ref
val include_dirs         : include_dir list ref
val hidden_include_dirs  : include_dir list ref
val include_paths_files : string list ref
val hidden_include_paths_files : string list ref
val print_variance       : bool ref
val fast                 : bool ref
val classic              : bool ref
val all_ppx              : string list ref
val principal            : bool ref
val real_paths           : bool ref
val recursive_types      : bool ref
val strict_sequence      : bool ref
val applicative_functors : bool ref
val typing_recovery      : bool ref
val nopervasives         : bool ref
val strict_formats       : bool ref
val syntax_quotations    : bool ref
val legacy_mode_syntax   : bool ref
type scope_arg =
  | Open of string
  | Open_cmi of { path : string; cmx_guaranteed : bool }
  | Open_global of string
  | Bind of string * string

val scope_args            : scope_arg list ref
val parameters           : string list ref
val as_parameter         : bool ref
val as_argument_for      : string option ref
val zero_alloc_check     : Zero_alloc_annotations.Check.t ref
val zero_alloc_assert    : Zero_alloc_annotations.Assert.t ref
val infer_with_bounds    : bool ref
val kind_verbosity : int ref
(* Dedicated flag for the ikinds kind checker (enabled by default). *)
val ikinds : bool ref

(** {1 Dummy values}
    Ignored by merlin but kept for compatibility with upstream code. *)
val annotations          : bool ref
val binary_annotations   : bool ref
val binary_annotations_cms   : bool ref
val shape_format         : shape_format ref
val store_occurrences    : bool ref
val print_types          : bool ref
val target_is_native     : unit -> bool
val dont_write_files     : bool ref
val error_size           : int ref (* max size of module related errors *)
val keep_locs            : bool ref
val keep_docs            : bool ref
val transparent_modules  : bool ref
val for_package          : string option ref
val debug                : bool ref
val unsafe               : bool ref
val opaque               : bool ref
val unboxed_types        : bool ref
val default_timings_precision : int
val all_profile_columns : profile_column list
val profile_columns : unit -> profile_column list
val profile_level : unit -> int
val dwarf_pedantic : bool ref
val gdwarf_config_shape_eval_depth : int option ref
val type_to_shape_max_depth : int option ref
val restrict_to_upstream_dwarf : bool ref
val gdwarf_config_max_evaluation_steps_per_variable : int option ref
val locs : bool ref
val locations            : bool ref
val ikinds_debug : bool ref
val continue_on_type_error : bool ref
val zap_mliless_modality_to_id : bool ref
val no_alias_deps : bool ref
val unique_ids : bool ref
val dump_dir : string option ref
val verbose_types : bool ref
val canonical_ids : bool ref
val error_style : Misc.Error_style.setting option ref
val enable_action_trace : bool ref
val debug_action_trace : bool ref
