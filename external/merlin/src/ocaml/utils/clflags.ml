type profile_column = [ `Time | `Alloc | `Counters ]
type shape_format = Old_merlin | Debugging_shapes
type include_dir =
  { path : string;
    cmx_guaranteed : bool;
  }

(** {0 OCaml compiler compatible command-line parameters} *)
let cmi_file = ref None
let include_dirs        = ref []
let hidden_include_dirs = ref []
let include_paths_files = ref ([] : string list) (* -I-paths *)
let hidden_include_paths_files = ref ([] : string list) (* -H-paths *)
let fast                = ref false
let classic             = ref false
let all_ppx             = ref []
let principal           = ref false
let real_paths          = ref true
let recursive_types     = ref false
let strict_sequence     = ref false
let applicative_functors = ref true
let typing_recovery     = ref true

let nopervasives        = ref false
let strict_formats      = ref true
let syntax_quotations   = ref Config.syntax_quotations
let legacy_mode_syntax  = ref Config.legacy_mode_syntax

type scope_arg =
  | Open of string
  | Open_cmi of { path : string; cmx_guaranteed : bool }
  | Open_global of string
  | Bind of string * string

let scope_args           = ref ([] : scope_arg list)
let parameters          = ref ([] : string list)
let as_parameter        = ref false
let as_argument_for     = ref None
let zero_alloc_check    = ref Zero_alloc_annotations.Check.Check_default
let zero_alloc_assert   = ref Zero_alloc_annotations.Assert.Assert_default
let infer_with_bounds   = ref false
let kind_verbosity = ref 0
let ikinds = ref true

let annotations         = ref false
let binary_annotations  = ref true
let binary_annotations_cms  = ref false
let shape_format        = ref Old_merlin
let store_occurrences   = ref true
let print_types         = ref false
let[@inline] target_is_native () = false
let error_size          = ref 500
let dont_write_files    = ref true
let keep_locs           = ref true
let keep_docs           = ref false
let transparent_modules = ref true
let for_package         = ref None
let debug               = ref false
let unsafe              = ref false
let opaque              = ref false
let unboxed_types       = ref false
let default_timings_precision = 3
let all_profile_columns : profile_column list = [ `Time; `Alloc; `Counters ]
let profile_columns ()  = []
let profile_level ()    = 0
let dwarf_pedantic      = ref false
let gdwarf_config_shape_eval_depth = ref None
let type_to_shape_max_depth = ref None
(* Merlin never emits DWARF debug info; keep the upstream-only
   restriction on. *)
let restrict_to_upstream_dwarf = ref true
let gdwarf_config_max_evaluation_steps_per_variable = ref None
let locs = ref true
let locations = ref true
let ikinds_debug = ref false
let continue_on_type_error = ref false
let zap_mliless_modality_to_id = ref false
let no_alias_deps = ref false
let unique_ids = ref false
let dump_dir = ref None
let verbose_types = ref false
let canonical_ids = ref false
let print_variance = ref false
let error_style = ref (Some Misc.Error_style.Merlin)
let enable_action_trace = ref false
let debug_action_trace = ref false
