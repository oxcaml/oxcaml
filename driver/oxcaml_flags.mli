(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2021 OCamlPro SAS                                    *)
(*   Copyright 2014--2021 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** OxCaml specific command line flags *)

val dump_cfg : bool ref
val dump_ssa : bool ref
val cfg_invariants : bool ref
val regalloc : Clflags.Register_allocator.t ref
val default_regalloc_linscan_threshold : int
val regalloc_linscan_threshold : int ref
val regalloc_params : string list ref
val regalloc_validate : bool ref

val vectorize : bool ref
val dump_vectorize : bool ref
val default_vectorize_max_block_size : int
val vectorize_max_block_size : int ref

val cfg_peephole_optimize: bool ref

val x86_peephole_optimize : bool ref
val x86_peephole_remove_mov_to_dead_register : bool ref
val x86_peephole_remove_redundant_cmp : bool ref
val x86_peephole_remove_redundant_extension : bool ref
val x86_peephole_combine_add_rsp : bool ref
val x86_peephole_remove_redundant_test : bool ref

val cfg_stack_checks : bool ref
val cfg_stack_checks_threshold : int ref

val cfg_eliminate_dead_code_validate : bool ref
val cfg_dominators_validate : bool ref
val cfg_liveness_validate : bool ref

val cfg_prologue_validate : bool ref
val cfg_prologue_shrink_wrap : bool ref
val cfg_prologue_shrink_wrap_threshold : int ref
val omit_leaf_frame_pointers : bool ref

val cfg_merge_blocks : bool ref

val cfg_block_layout : bool ref

val cfg_value_propagation : bool ref
val cfg_value_propagation_float : bool ref
val cfg_value_propagation_flow : bool ref

val cfg_copy_propagation : bool ref

val reorder_blocks_random : int option ref
val align_loops : bool ref
val module_entry_functions_section : bool ref

val dasm_comments : bool ref


val default_heap_reduction_threshold : int
val heap_reduction_threshold : int ref
val dump_zero_alloc : bool ref
val disable_zero_alloc_checker : bool ref
val disable_precise_zero_alloc_checker : bool ref
val davail : bool ref
val dranges : bool ref

type zero_alloc_checker_details_cutoff =
  | Keep_all
  | At_most of int  (* n > 0 *)
  | No_details

val zero_alloc_checker_details_cutoff : zero_alloc_checker_details_cutoff ref
val default_zero_alloc_checker_details_cutoff : zero_alloc_checker_details_cutoff
val zero_alloc_checker_details_extra : bool ref

type zero_alloc_checker_join =
  | Keep_all
  | Widen of int  (* n > 0 *)
  | Error of int (* n > 0 *)

val zero_alloc_checker_join : zero_alloc_checker_join ref
val default_zero_alloc_checker_join : zero_alloc_checker_join

module Function_layout : sig
  type t =
    | Topological
    | Source

  val to_string : t -> string
  val of_string : string -> t option
  val default :t

  val all : t list
end


val function_layout : Function_layout.t ref

(** Whether the backend may fuse floating-point operations into single
    operations that round only once, e.g. a multiplication and an addition
    into a fused multiply-add. *)
val float_op_fusion : bool ref

val disable_builtin_check : bool ref
val allow_long_frames : bool ref
val max_long_frames_threshold : int
val long_frames_threshold : int ref
val branch_relaxation_max_displacement : int ref
val caml_apply_inline_fast_path : bool ref

val use_ssa : bool ref

val ssa_simplify : bool ref

val ssa_sink : bool ref

val ssa_validate : bool ref

type function_result_types = Never | Functors_only | All_functions
type join_algorithm = Binary | N_way | Checked
type opt_level = Oclassic | O2 | O3 | O4
type 'a or_default = Set of 'a | Default

val dump_inlining_paths : bool ref

val opt_level : opt_level or_default ref

val internal_assembler : bool ref

val verify_binary_emitter : bool ref

val gc_timings : bool ref

val use_cached_generic_functions : bool ref

(** Set by -cached-generic-functions-path.  When unset, the archive is looked
    up in the selected codegen variant's standard-library root.  Either way,
    [Asmlink.cached_generic_functions_archive] is the file that a link uses:
    a path given here that lies inside the library root is redirected
    to the selected variant's tree like any other. *)
val cached_generic_functions_path : string option ref

val dissector_assume_lld_without_64_bit_eh_frames : bool ref

val dissector_max_linker_parallelism : Misc.Maybe_bounded.t ref

val manual_module_init : bool ref

val symbol_visibility_protected : bool ref

val dump_llvmir : bool ref
val keep_llvmir : bool ref
val llvm_path : string option ref
val llvm_flags : string ref

(** Cleared by [-fno-asan], which leaves the unit uninstrumented without
    changing its codegen variant: an asan-variant unit ([-asan], see
    [Clflags.address_sanitizer]) still compiles against the asan library
    tree, records the asan fingerprint and links only into AddressSanitizer
    programs. *)
val asan_instrumentation : bool ref

val fdo_counters : bool ref

module Flambda2 : sig
  val debug : bool ref
  val reaper_debug_flags : string list ref

  module Default : sig
    val classic_mode : bool
    val join_points : bool
    val unbox_along_intra_function_control_flow : bool
    val backend_cse_at_toplevel : bool
    val cse_depth : int
    val join_depth : int
    val join_algorithm : join_algorithm
    val function_result_types : function_result_types
    val enable_reaper : bool
    val reaper_local_fields : bool
    val reaper_unbox : bool
    val reaper_max_unbox_size : int
    val reaper_change_calling_conventions : bool
    val lto_support : bool
    val simplify_stubs : bool
    val unicode : bool
    val kind_checks : bool
    val match_in_match : bool
  end

  (* CR-someday lmaurer: We could eliminate most of the per-flag boilerplate using GADTs
     and heterogeneous maps. Whether that's an improvement is a fair question. *)

  type flags = {
    classic_mode : bool;
    join_points : bool;
    unbox_along_intra_function_control_flow : bool;
    backend_cse_at_toplevel : bool;
    cse_depth : int;
    join_depth : int;
    join_algorithm : join_algorithm;
    function_result_types : function_result_types;
    enable_reaper : bool;
    reaper_local_fields : bool;
    reaper_unbox : bool;
    reaper_max_unbox_size : int;
    reaper_change_calling_conventions : bool;
    lto_support : bool;
    simplify_stubs : bool;
    unicode : bool;
    kind_checks : bool;
    match_in_match : bool;
  }

  val default_for_opt_level : opt_level or_default -> flags

  val function_result_types : function_result_types or_default ref

  val classic_mode : bool or_default ref
  val join_points : bool or_default ref
  val unbox_along_intra_function_control_flow : bool or_default ref
  val backend_cse_at_toplevel : bool or_default ref
  val cse_depth : int or_default ref
  val join_depth : int or_default ref
  val join_algorithm : join_algorithm or_default ref
  val enable_reaper : bool or_default ref
  val reaper_local_fields : bool or_default ref
  val reaper_unbox : bool or_default ref
  val reaper_max_unbox_size : int or_default ref
  val reaper_change_calling_conventions : bool or_default ref
  val lto_support : bool or_default ref
  val simplify_stubs : bool or_default ref
  val unicode : bool or_default ref
  val kind_checks : bool or_default ref
  val match_in_match : bool or_default ref

  module Dump : sig
    type target = Nowhere | Main_dump_stream | File of Misc.filepath
    type pass = Last_pass | This_pass of string

    val rawfexpr : target ref
    val fexpr : target ref
    val fexpr_after : pass ref
    val fexpr_annot : bool ref
    val fexpr_annot_after : string list ref
    val fexpr_print_branch_annotations : bool ref
    val fexpr_print_fdo_counters : bool ref
    val slot_offsets : bool ref
    val freshen : bool ref
    val flow : bool ref
    val simplified : bool ref
    val simplify : bool ref
    val reaper : bool ref
  end

  module Expert : sig
    module Default : sig
      val fallback_inlining_heuristic : bool
      val inline_effects_in_cmm : bool
      val cmm_safe_subst : bool
      val phantom_lets : bool
      val max_block_size_for_projections : int option
      val max_unboxing_depth : int
      val can_inline_recursive_functions : bool
      val max_function_simplify_run : int
      val shorten_symbol_names : bool
      val cont_lifting_budget : int
      val cont_spec_threshold : float
    end

    type flags = {
      fallback_inlining_heuristic : bool;
      inline_effects_in_cmm : bool;
      cmm_safe_subst : bool;
      phantom_lets : bool;
      max_block_size_for_projections : int option;
      max_unboxing_depth : int;
      can_inline_recursive_functions : bool;
      max_function_simplify_run : int;
      shorten_symbol_names : bool;
      cont_lifting_budget : int;
      cont_spec_threshold : float;
    }

    val default_for_opt_level : opt_level or_default -> flags

    val fallback_inlining_heuristic : bool or_default ref
    val inline_effects_in_cmm : bool or_default ref
    val cmm_safe_subst : bool or_default ref
    val phantom_lets : bool or_default ref
    val max_block_size_for_projections : int option or_default ref
    val max_unboxing_depth : int or_default ref
    val can_inline_recursive_functions : bool or_default ref
    val max_function_simplify_run : int or_default ref
    val shorten_symbol_names : bool or_default ref
    val cont_lifting_budget : int or_default ref
    val cont_spec_threshold : float or_default ref
  end

  module Debug : sig
    module Default : sig
      val concrete_types_only_on_canonicals : bool
      val keep_invalid_handlers : bool
    end

    val concrete_types_only_on_canonicals : bool ref
    val keep_invalid_handlers : bool ref
  end

  module Inlining : sig
    type inlining_arguments = private {
      max_depth : int;
      max_rec_depth : int;
      call_cost : float;
      alloc_cost : float;
      prim_cost : float;
      branch_cost : float;
      indirect_call_cost : float;
      poly_compare_cost : float;
      small_function_size : int;
      large_function_size : int;
      small_functor_size : int;
      large_functor_size : int;
      threshold : float;
    }

    module Default : sig
      val default_arguments : inlining_arguments
      val speculative_inlining_only_if_arguments_useful : bool
      val speculative_inlining_track_lifted_constants : bool
    end

    val oclassic_arguments : inlining_arguments
    val o2_arguments : inlining_arguments
    val o3_arguments : inlining_arguments

    val max_depth : Clflags.Int_arg_helper.parsed ref
    val max_rec_depth : Clflags.Int_arg_helper.parsed ref

    val call_cost : Clflags.Float_arg_helper.parsed ref
    val alloc_cost : Clflags.Float_arg_helper.parsed ref
    val prim_cost : Clflags.Float_arg_helper.parsed ref
    val branch_cost : Clflags.Float_arg_helper.parsed ref
    val indirect_call_cost : Clflags.Float_arg_helper.parsed ref
    val poly_compare_cost : Clflags.Float_arg_helper.parsed ref

    val small_function_size : Clflags.Int_arg_helper.parsed ref
    val large_function_size : Clflags.Int_arg_helper.parsed ref

    val small_functor_size : Clflags.Int_arg_helper.parsed ref
    val large_functor_size : Clflags.Int_arg_helper.parsed ref

    val threshold : Clflags.Float_arg_helper.parsed ref

    val speculative_inlining_only_if_arguments_useful : bool ref

    val speculative_inlining_track_lifted_constants : bool ref

    val report_bin : bool ref
  end
end

val opt_flag_handler : Clflags.Opt_flag_handler.t

(** Check that the codegen-variant axis settings of the current invocation
    ([Clflags.frame_pointers], [Clflags.stack_checks],
    [Clflags.address_sanitizer], [Clflags.poll_insertion]) are supported on
    this target and mutually consistent
    ([Codegen_variant.check_supported]), and that the backend selected for
    OCaml code can generate code for them; exits with an error otherwise.
    Run at the start of the compilation of a unit to native code and of a
    link; does nothing when the target is JSIR, which ignores the
    settings. *)
val validate_codegen_variant : unit -> unit
