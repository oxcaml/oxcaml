(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Gallium, INRIA Rocquencourt           *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2010 Institut National de Recherche en Informatique et     *)
(*     en Automatique                                                     *)
(*   Copyright 2013--2016 OCamlPro SAS                                    *)
(*   Copyright 2014--2016 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Compilation environments for compilation units *)

open Cmx_format

val reset : Unit_info.t -> unit
        (* Reset the environment and record the name of the unit being
           compiled (including any associated -for-pack prefix). *)

val reset_info_tables: unit -> unit

val current_zero_alloc_info : unit -> Zero_alloc_info.t
        (* Return the zero-alloc info for the unit being compiled. *)

val current_generic_fns : unit -> generic_fns
        (* Return the generic functions for the unit being compiled. *)

val current_sections : unit -> File_sections.Builder.t
        (* Return the file sections builder for the unit being compiled. *)

val get_export_info : unit_infos -> Flambda2_cmx.Flambda_cmx_format.t option

val get_global_export_info : Compilation_unit.Found.t
  -> Flambda2_cmx.Flambda_cmx_format.t option
        (* Means of getting the export info found in the
           .cmx file of the given unit. The .cmx file is read from the
           location recorded on the unit, if any (see
           [Compilation_unit.Found]), and otherwise searched for in the
           load path. *)

val get_unit_export_info
  : Compilation_unit.Found.t -> Flambda2_cmx.Flambda_cmx_format.t option

val get_static_data :
  Compilation_unit.t -> Slambda.CU_data.t option
        (* Returns [None] if the .cmx file cannot be located. *)

val set_export_info : Flambda2_cmx.Flambda_cmx_format.raw -> unit
        (* Set the export information for the current unit. *)

val set_lto_info : Flambda2_reaper.Lto_info.t -> unit
        (* Set the LTO information for the current unit. *)

val set_laws : Laws_data.t -> unit
        (* Record the laws data of the current unit. Fatal error if laws
           data has already been recorded for the unit. *)

val need_curry_fun:
  Lambda.function_kind -> Cmm.machtype list -> Cmm.machtype -> unit
val need_apply_fun:
  Cmm.machtype list -> Cmm.machtype -> Cmx_format.return_mode -> unit
val need_send_fun:
  Cmm.machtype list -> Cmm.machtype -> Cmx_format.return_mode -> unit
        (* Record the need of a currying (resp. application,
           message sending) function with the given arity *)

val cached_zero_alloc_info : Zero_alloc_info.t
        (* Return cached information about functions
           (from other complication units) that satisfy certain properties. *)

val cache_zero_alloc_info : Zero_alloc_info.t -> unit
        (* [cache_zero_alloc_info c] adds [c] to [cached_zero_alloc_info] *)

val need_stdlib_location: unit -> unit
        (* Record that caml_standard_library_nat needs to be initialised if this
           unit is linked. *)

val new_const_symbol : unit -> string

val read_unit_info: string -> unit_infos * Digest.t
        (* Read infos and MD5 from a [.cmx] file. *)
val write_unit_info: unit_infos -> string -> unit
        (* Save the given infos in the given file *)
val build_unit_info:
  main_module_block_format:Lambda.main_module_block_format ->
  static_data:Slambda.CU_data.t ->
  unit_infos
        (* Build the infos for the current unit. *)
val save_unit_info:
  string -> main_module_block_format:Lambda.main_module_block_format ->
  static_data:Slambda.CU_data.t ->
  unit
        (* Save the infos for the current unit in the given file *)
val cache_unit_info: unit_infos -> unit
        (* Enter the given infos in the cache.  The infos will be
           honored by [symbol_for_global] and [global_approx]
           without looking at the corresponding .cmx file. *)

val require_global: Compilation_unit.t -> unit
        (* Enforce a link dependency of the current compilation
           unit to the required module *)

val load_global: Compilation_unit.Found.t -> unit
        (* Read the .cmx file of the given unit, if not read already *)

val read_library_info: string -> library_infos

val record_external_symbols : unit -> unit

(* CR mshinwell: see comment in .ml
val ensure_sharing_between_cmi_and_cmx_imports :
  (_ * (Compilation_unit.t * _) option) list ->
  (Compilation_unit.t * 'a) list ->
  (Compilation_unit.t * 'a) list
*)

type error =
    Not_a_unit_info of string
  | Corrupted_unit_info of string
  | Illegal_renaming of Compilation_unit.t * Compilation_unit.t * string
  | Recorded_cmx_unavailable of
      { unit : Compilation_unit.t;
        cmx_path : Misc.filepath;
        filename : Misc.filepath option;
      }
    (* [cmx_path] is the location recorded for [unit]'s .cmx file by a .cmx
       file loaded earlier (see [Compilation_unit.Found]), which could not be
       resolved against the manifest files root ([filename = None]) or
       resolved to a file that does not exist. *)

exception Error of error

val report_error: error Format_doc.format_printer
val report_error_doc: error Format_doc.printer
