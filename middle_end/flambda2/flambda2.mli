(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2019 OCamlPro SAS                                    *)
(*   Copyright 2014--2019 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(** Translate Lambda code to Cmm using Flambda 2. This function is not currently
    re-entrant. *)
val lambda_to_cmm :
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  keep_symbol_tables:bool ->
  Lambda.program ->
  Cmm.phrase list

(** Translate a file of Lean's LCNF code (see [Lcnf]) to Cmm using Flambda 2,
    for the current compilation unit. Also returns the format of the unit's
    module block. [runtime_field] and [imported_unit] are the lookups in the
    typing environment that the translation needs (see
    [Lcnf_to_flambda.convert]). *)
val lcnf_to_cmm :
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  keep_symbol_tables:bool ->
  compilation_unit:Compilation_unit.t ->
  source_file:string ->
  runtime_field:(string -> int option) ->
  imported_unit:(string -> Compilation_unit.t) ->
  Cmm.phrase list * Lambda.main_module_block_format

(** Translate Lambda code to the js_of_ocaml IR using Flambda 2. This function
    is not currently re-entrant. *)
val lambda_to_jsir :
  ppf_dump:Format.formatter ->
  prefixname:string ->
  keep_symbol_tables:bool ->
  Lambda.program ->
  Optcomp_intf.jsir_program

val link_jsir :
  register_globals:bool ->
  Jsoo_imports.Code.jsir_file list ->
  Jsoo_imports.Code.program

type flambda_result =
  { flambda : Flambda_unit.t;
    all_code : Exported_code.t;
    offsets : Exported_offsets.t;
    reachable_names : Flambda2_nominal.Name_occurrences.t
  }

(** Translate Lambda code into (potentially Simplified) Flambda 2. This function
    is not currently re-entrant. *)
val lambda_to_flambda :
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  Lambda.program ->
  flambda_result

val flambda_to_flambda :
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  code_slot_offsets:Slot_offsets.t Flambda2_identifiers.Code_id.Map.t ->
  Flambda_unit.t ->
  flambda_result

val reset_symbol_tables : unit -> unit

val get_module_info :
  Compilation_unit.t -> Flambda2_cmx.Flambda_cmx_format.t option

(** Used in toplevel expect test tool *)
val register_compilation_unit_callback : (Compilation_unit.t -> unit) -> unit
