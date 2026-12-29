(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 2005 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)



(** Command line flags *)

(** Optimization parameters represented as ints indexed by round number. *)
module Int_arg_helper : sig
  type parsed

  val parse : string -> string -> parsed ref -> unit

  type parse_result =
    | Ok
    | Parse_failed of exn
  val parse_no_error : string -> parsed ref -> parse_result

  val get : key:int -> parsed -> int
  val default : int -> parsed
end

(** Optimization parameters represented as floats indexed by round number. *)
module Float_arg_helper : sig
  type parsed

  val parse : string -> string -> parsed ref -> unit

  type parse_result =
    | Ok
    | Parse_failed of exn
  val parse_no_error : string -> parsed ref -> parse_result

  val get : key:int -> parsed -> float
  val default : float -> parsed
end
val set_int_arg :
    int option -> Int_arg_helper.parsed ref -> int -> int option -> unit
val set_float_arg :
    int option -> Float_arg_helper.parsed ref -> float -> float option -> unit

type profile_column = [ `Time | `Alloc | `Counters ]
type profile_granularity_level = File_level | Function_level | Block_level
type flambda_invariant_checks = No_checks | Light_checks | Heavy_checks
type dwarf_fission = Fission_none | Fission_objcopy | Fission_dsymutil
type shape_format = Old_merlin | Debugging_shapes
type gdwarf_fidelity =
  | Fidelity_low | Fidelity_medium | Fidelity_high
  | Fidelity_very_high | Fidelity_ultra_high | Fidelity_unlimited
type include_dir =
  { path : string;
    cmx_guaranteed : bool;
  }

module Dwarf_config_defaults : sig
  val shape_reduce_depth : int option
  val shape_eval_depth : int option
  val max_cms_files_per_unit : int option
  val max_cms_files_per_variable : int option
  val max_type_to_shape_depth : int option
  val max_shape_reduce_steps_per_variable : int option
  val max_evaluation_steps_per_variable : int option
  val shape_reduce_fuel : int option
end

val objfiles : string list ref
val ccobjs : string list ref
val dllibs : (suffixed:bool * string) list ref
val cmi_file : string option ref
val compile_only : bool ref
val output_name : string option ref
val include_dirs : include_dir list ref
val hidden_include_dirs : include_dir list ref
val include_manifests : string list ref
val hidden_include_manifests : string list ref

type hidden_include_file =
  { basename : string;
    actual_path : string;
    cmx_guaranteed : bool;
  }

val hidden_include_files : hidden_include_file list ref
val parse_hidden_include_file :
  cmx_guaranteed:bool -> string -> (hidden_include_file, string) result
val standard_library_default : string option ref
val no_std_include : bool ref
val no_cwd : bool ref
val print_types : bool ref
val make_archive : bool ref
val debug : bool ref
val debug_ocamldebug_types : bool ref
val debug_full : bool ref
val restrict_to_upstream_dwarf : bool ref
val dwarf_c_toolchain_flag : string ref
val dwarf_fission : dwarf_fission ref
val dwarf_pedantic : bool ref
val gdwarf_config_shape_reduce_depth : int option ref
val gdwarf_config_shape_eval_depth : int option ref
val gdwarf_config_max_cms_files_per_unit : int option ref
val gdwarf_config_max_cms_files_per_variable : int option ref
val gdwarf_config_max_shape_reduce_steps_per_variable : int option ref
val gdwarf_config_max_evaluation_steps_per_variable : int option ref
val gdwarf_config_shape_reduce_fuel : int option ref
val gdwarf_fidelity : gdwarf_fidelity option ref
val gdwarf_fidelity_of_string : string -> gdwarf_fidelity option
val set_gdwarf_fidelity : gdwarf_fidelity -> unit
val unsafe : bool ref
val use_linscan : bool ref
val link_everything : bool ref
val requires_metaprogramming : bool ref
val uses_metaprogramming : bool ref
val custom_runtime : bool ref
val no_check_prims : bool ref
val bytecode_compatible_32 : bool ref
val thunkify_cu_init : bool ref
val output_c_object : bool ref
val output_complete_object : bool ref
val output_complete_executable : bool ref
val all_ccopts : string list ref
val classic : bool ref
val nopervasives : bool ref
val match_context_rows : int ref
val safer_matching : bool ref
type scope_arg =
  | Open of string
  | Open_cmi of { path : string; cmx_guaranteed : bool }
  | Open_global of string
  | Bind of string * string

val scope_args : scope_arg list ref
val preprocessor : string option ref
val all_ppx : string list ref
val absname : bool ref
val locs : bool ref
val directory : string option ref
val annotations : bool ref
val binary_annotations : bool ref
val binary_annotations_cms : bool ref
val shape_format : shape_format ref
val type_to_shape_max_depth : int option ref
val store_occurrences : bool ref
val use_threads : bool ref
val noassert : bool ref
val verbose : bool ref
val verbose_types : bool ref
val noprompt : bool ref
val nopromptcont : bool ref
val init_file : string option ref
val noinit : bool ref
val noversion : bool ref
val use_prims : string ref
val use_runtime : string ref
val target_bindir : string ref
val launch_method : Config.launch_method ref
val search_method : Config.search_method ref
val plugin : bool ref
val principal : bool ref
val print_variance : bool ref
val real_paths : bool ref
val recursive_types : bool ref
val strict_sequence : bool ref
val strict_formats : bool ref
val applicative_functors : bool ref
val pure_applicative_functors : bool ref
val pure_applicative_functor_args : bool ref
val pure_applicative_functors_log : string option ref
(* Lines logged when [-pure-app-funct-log +cms] is given, appended to the
   .cms file after its contents. *)
val pure_applicative_functors_census : string list ref
(* Uids (as printed) of module bindings of impure applicative functors,
   recorded when logging. *)
val pure_applicative_functors_impure_uids : string list ref
(* -pure-app-funct-generative: a file of uids of functors to treat as
   generative (not applicative). *)
val pure_applicative_functors_generative : string option ref
(* Called before the census is written, to add the lines that can only be
   computed once the whole unit has been typed. *)
val pure_applicative_functors_flush : (unit -> unit) ref
(* -pure-functor-args: functors applied inside the arguments of functor
   applications in paths must be pure ([[@pure]]). *)
val pure_functor_args : bool ref
(* -pure-functor-log: a file to append the pure functor census to, or "+cms"
   to append it to the .cms file (in [pure_applicative_functors_census]).
   Logging does not enforce the rule: only -pure-functor-args does. *)
val pure_functor_log : string option ref
(* With -pure-functor-log, the uids (as printed) of the module bindings of
   applicative functors, whose declarations are recorded in the census. *)
val pure_functor_def_uids : string list ref
(* -pure-functor-args-strict: the result of an impure functor must not
   mention its own modules in the arguments of functor applications. *)
val pure_functor_args_strict : bool ref
val typing_recovery : bool ref
val make_runtime : bool ref
val c_compiler : string option ref
val no_auto_link : bool ref
val dllpaths : string list ref
val make_package : bool ref
val for_package : string option ref
val error_size : int ref
val float_const_prop : bool ref
val no_alias_deps : bool ref
val unique_ids : bool ref
val canonical_ids : bool ref
val locations : bool ref
val parameters : string list ref
val as_parameter : bool ref
val as_argument_for : string option ref
val instantiate : bool ref
val functorize : bool ref
val dump_source : bool ref
val dump_parsetree : bool ref
val dump_typedtree : bool ref
val dump_shape : bool ref
val dump_tlambda : bool ref
val dump_matchcomp : bool ref
val dump_rawlambda : bool ref
val dump_lambda : bool ref
val dump_blambda : bool ref
val dump_letreclambda : bool ref
val dump_rawclambda : bool ref
val dump_clambda : bool ref
val dump_rawflambda : bool ref
val dump_flambda : bool ref
val dump_flambda_let : int option ref
val dump_instr : bool ref
val keep_camlprimc_file : bool ref
val keep_asm_file : bool ref
val optimize_for_speed : bool ref
val dump_cmm : bool ref
val dump_cse : bool ref
val dump_linear : bool ref
val debug_ocaml : bool ref
val keep_startup_file : bool ref

module Target : sig
  type t =
    | Bytecode
    | Native
    | Js_of_ocaml
    | Wasm_of_ocaml
end

module Jsir_target : sig
  type t =
    | Js
    | Wasm

  val program_name : t -> string
end

val set_target : Target.t -> unit
val target_is_native : unit -> bool
val target_is_bytecode : unit -> bool

(** Whether the target is one of the JSIR targets. *)
val target_is_jsir : unit -> bool
val jsir_target : unit -> Jsir_target.t option
val jsir_target_exn : unit -> Jsir_target.t

(** The invocations of [js_of_ocaml] (or [wasm_of_ocaml] with
    [-target wasm_of_ocaml]) that options can be passed through to, with
    [-jsoo-opt-<phase>] (and [-jsoo-opt] for all of them):
    - [Compile]: [js_of_ocaml compile], producing a unit's [.cmo-js]
      ([.cmo-wasm]), or compiling the whole program when linking an executable
      with [-link-jsir];
    - [Archive]: [js_of_ocaml link -a], producing a [.cma-js] ([.cma-wasm])
      ([-a]); not run with [-link-jsir];
    - [Runtime]: [js_of_ocaml build-runtime], when linking an executable (not
      run with [-link-jsir]);
    - [Link]: [js_of_ocaml link], when linking an executable (not run with
      [-link-jsir]). *)
module Jsoo_phase : sig
  type t = All | Compile | Archive | Runtime | Link

  val all : t list

  (** The command-line flag, e.g. [-jsoo-opt-compile]. *)
  val flag : t -> string
end

(** The options given for a phase, most recent first. *)
val jsoo_opts : Jsoo_phase.t -> string list ref

module Jsoo_effects : sig
  type t = Disabled | Cps | Double_translation | Jspi | Native

  val all : t list

  val to_string : t -> string

  val of_string : string -> t option

  (** The values supported by a target, in the order of [all]. *)
  val supported_by : Jsir_target.t -> t list

  (** The value used when [-jsoo-effects] is not given: [Double_translation]
      for [Js] and [Jspi] for [Wasm]. *)
  val default : Jsir_target.t -> t
end

(** Whether the units of an executable are linked as JSIR into one program
    that [js_of_ocaml] (or [wasm_of_ocaml]) compiles as a whole, instead of
    being compiled one by one and linked by [js_of_ocaml link]. Object files
    then hold JSIR (see [Jscomp]). *)
val link_jsir : bool ref

val jsir_inlined_frames : bool ref
val set_jsoo_effects : Jsoo_effects.t -> unit
val jsoo_effects : unit -> Jsoo_effects.t option

val default_inline_threshold : float
val inline_threshold : Float_arg_helper.parsed ref
val inlining_report : bool ref
val simplify_rounds : int option ref
val default_simplify_rounds : int ref
val rounds : unit -> int
val default_inline_max_unroll : int
val inline_max_unroll : Int_arg_helper.parsed ref
val default_inline_toplevel_threshold : int
val inline_toplevel_threshold : Int_arg_helper.parsed ref
val default_inline_call_cost : int
val default_inline_alloc_cost : int
val default_inline_prim_cost : int
val default_inline_branch_cost : int
val default_inline_indirect_cost : int
val default_inline_lifting_benefit : int
val inline_call_cost : Int_arg_helper.parsed ref
val inline_alloc_cost : Int_arg_helper.parsed ref
val inline_prim_cost : Int_arg_helper.parsed ref
val inline_branch_cost : Int_arg_helper.parsed ref
val inline_indirect_cost : Int_arg_helper.parsed ref
val inline_lifting_benefit : Int_arg_helper.parsed ref
val default_inline_branch_factor : float
val inline_branch_factor : Float_arg_helper.parsed ref
val dont_write_files : bool ref
val std_include_flag : string -> string
val std_include_dir : unit -> string list
val shared : bool ref
val dlcode : bool ref
val pic_code : bool ref
val runtime_variant : string ref
val ocamlrunparam : string ref
val with_runtime : bool ref
val force_slash : bool ref
val keep_docs : bool ref
val keep_locs : bool ref
val opaque : bool ref
val default_timings_precision : int
val timings_precision : int ref
val all_profile_columns : profile_column list
val profile_columns : profile_column list ref
val profile_level : int ref
val set_profile_columns : profile_column list -> unit
val set_profile_level : int -> unit
val profile_granularity : profile_granularity_level ref
val profile_output_name : string option ref
val all_profile_granularity_levels : string list
val set_profile_granularity : string -> unit
val flambda_invariant_checks : flambda_invariant_checks ref
val unbox_closures : bool ref
val unbox_closures_factor : int ref
val default_unbox_closures_factor : int
val unbox_free_vars_of_closures : bool ref
val unbox_specialised_args : bool ref
val clambda_checks : bool ref
val cmm_invariants : bool ref
val check_machtypes : bool ref
val parsetree_ghost_loc_invariant : bool ref
val default_inline_max_depth : int
val inline_max_depth : Int_arg_helper.parsed ref
val remove_unused_arguments : bool ref
val dump_flambda_verbose : bool ref
val dump_jsir : bool ref
val classic_inlining : bool ref
val afl_instrument : bool ref
val afl_inst_ratio : int ref
val gated_trace_pc_guard : bool ref
val gated_trace_pc_guard_define_gate : bool ref
val function_sections : bool ref
val probes : bool ref
val kind_verbosity : int ref
val emit_optimized_probes : bool ref
val supports_optimized_probes : bool

val llvm_backend : bool ref

(* Dedicated flag for the ikinds kind checker (enabled by default). *)
val ikinds : bool ref
val ikinds_debug : bool ref

val all_passes : string list ref
val dumped_pass : string -> bool
val set_dumped_pass : string -> bool -> unit

val dump_into_file : bool ref
val dump_into_csv : bool ref
val dump_dir : string option ref
val enable_action_trace : bool ref
val debug_action_trace : bool ref

val keyword_edition: string option ref
val parse_keyword_edition: string -> (int*int) option * string list

(** Whether quotation syntax is lexed in a file that has not yet used the
    [#syntax quotations] directive. Defaults to the configure-time setting. *)
val syntax_quotations : bool ref

(** Whether the legacy [local_] and [global_] mode syntax is accepted.
    Defaults to the configure-time setting. *)
val legacy_mode_syntax : bool ref

(* Support for flags that can also be set from an environment variable *)
type 'a env_reader = {
  parse : string -> 'a option;
  print : 'a -> string;
  usage : string;
  env_var : string;
}

val color : Misc.Color.setting option ref
val color_reader : Misc.Color.setting env_reader

val error_style : Misc.Error_style.setting option ref
val error_style_reader : Misc.Error_style.setting env_reader

val unboxed_types : bool ref

val dump_debug_uids : bool ref         (* -ddebug-uids *)

val dump_debug_uid_tables : bool ref   (* -ddebug-uid-tables *)

val insn_sched : bool ref
val insn_sched_default : bool

module Opt_flag_handler : sig
  type t = {
    set_oclassic : unit -> unit;
    set_o2 : unit -> unit;
    set_o3 : unit -> unit;
    set_o4 : unit -> unit;
  }

  val default : t

  val set : t -> unit
end

val set_oclassic : unit -> unit
val set_o2 : unit -> unit
val set_o3 : unit -> unit
val set_o4 : unit -> unit

module Compiler_ir : sig
  type t = Linear | Cfg | Llvmir
  val all : t list
  val to_string : t -> string
  val extension : t -> string
  val extract_extension_with_pass : string -> (t * string) option
end

module Compiler_pass : sig
  type t = Parsing | Typing | Transl | Lambda | Middle_end
         | Linearization | Emit | Simplify_cfg | Selection
         | Register_allocation | Llvmize
  val of_string : string -> t option
  val to_string : t -> string
  val is_compilation_pass : t -> bool
  val available_pass_names : filter:(t -> bool) -> native:bool -> string list
  val can_save_ir_after : t -> bool
  val can_save_ir_before : t -> bool
  val compare : t -> t -> int
  val to_output_filename: t -> prefix:string -> string
  val of_input_filename: string -> t option
end

val stop_after : Compiler_pass.t option ref
val should_stop_after : Compiler_pass.t -> bool
val set_save_ir_after : Compiler_pass.t -> bool -> unit
val set_save_ir_before : Compiler_pass.t -> bool -> unit
val should_save_ir_after : Compiler_pass.t -> bool
val should_save_ir_before : Compiler_pass.t -> bool

module Register_allocator : sig
  type t =
    | Cfg
    | Irc
    | Ls
    | Gi
  val equal : t -> t -> bool
  val to_string : t -> string
  val of_string : string -> t option
  val assoc_list : (string * t) list
  val format : Format.formatter -> t -> unit
end

val is_flambda2 : unit -> bool

module Dump_option : sig
  type t =
    | Source
    | Parsetree
    | Typedtree
    | Shape
    | Match_comp
    | Raw_lambda
    | Lambda
    | Instr
    | Raw_clambda
    | Clambda
    | Raw_flambda
    | Flambda
      (* Note: no support for [-dflambda-let <stamp>] for now. *)
    | Cmm
    | CSE
    | Linear

  val compare : t -> t -> int

  val of_string : string -> t option
  val to_string : t -> string

  val flag : t -> bool ref

  val available : t -> (unit, string) Result.t
end

val arg_spec : (string * Arg.spec * string) list ref

(* [add_arguments __LOC__ args] will add the arguments from [args] at
   the end of [arg_spec], checking that they have not already been
   added by [add_arguments] before. A warning is printed showing the
   locations of the function from which the argument was previously
   added. *)
val add_arguments : string -> (string * Arg.spec * string) list -> unit

(* [create_usage_msg program] creates a usage message for [program] *)
val create_usage_msg: string -> string
(* [print_arguments usage] print the standard usage message *)
val print_arguments : string -> unit

(* [reset_arguments ()] clear all declared arguments *)
val reset_arguments : unit -> unit

(* [zero_alloc_check] specifies which zero_alloc attributes to check. *)
val zero_alloc_check : Zero_alloc_annotations.Check.t ref
(* [zero_alloc_assert] specifies which zero_alloc attributes to add. *)
val zero_alloc_assert : Zero_alloc_annotations.Assert.t ref

val no_auto_include_otherlibs : bool ref

val dissector : bool ref
val dissector_partition_size_default : float
val dissector_partition_size : float option ref
val ddissector : bool ref
val ddissector_sizes : bool ref
val ddissector_verbose : bool ref
val ddissector_partitions : bool ref
val ddissector_inputs : string option ref

val stubs_forward_inlining : bool ref

val prepend_directory : string -> string

val set_restrict_to_upstream_dwarf : unit -> unit
val no_restrict_to_upstream_dwarf : unit -> unit
