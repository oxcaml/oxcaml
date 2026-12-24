(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

(** Native compilation of files of Lean's LCNF code. *)

(** The reasons for which {!implementation} does not compile an LCNF file. *)
type error =
  | Not_native  (** The target of the compiler is not native code. *)
  | Classic_mode
      (** Flambda 2 is in classic mode (see
          {!Oxcaml_flags.Flambda2.classic_mode_is_enabled}). *)
  | Stop_after of string
      (** [-stop-after] is given, with the pass of this name. *)
  | Print_types  (** [-i] is given. *)
  | Interface_not_found of string
      (** The compiled interface of the unit, which is the file of this name,
          does not exist or cannot be reached. *)
  | Marker_not_found
      (** The interface [Lean_from_lcnf] of the Lean runtime is not on the load
          path. *)

exception Error of Location.t * error
(** Raised by {!implementation}, with the location of the LCNF file. The driver
    reports it as an error at that location. *)

type lcnf_to_cmm =
  ppf_dump:Format.formatter ->
  prefixname:string ->
  machine_width:Target_system.Machine_width.t ->
  compilation_unit:Compilation_unit.t ->
  runtime_field:(string -> int option) ->
  imported_unit:(string -> Compilation_unit.t) ->
  stub_missing_externs:bool ->
  library_unit:bool ->
  string ->
  Cmm.phrase list * Lambda.main_module_block_format * Compilation_unit.Set.t
(** The type of [Flambda2.lcnf_to_cmm], which the compiler's library cannot
    reference. The function translates the LCNF file of the given name, for the
    unit [compilation_unit], and returns the Cmm code, the format of the unit's
    module block and the other units that the code refers to. [runtime_field]
    and [imported_unit] are the lookups in the typing environment that the
    translation needs (see {!Lean_lookup}). [stub_missing_externs] is the value
    of [-lean-stub-missing-externs]. [library_unit] is whether the unit is a
    unit of Lean's libraries, as opposed to a module of the user. *)

val backend_flags : argv:string array -> Misc.ref_and_value list
(** The settings of the backend flags with which an LCNF file is compiled by
    default, where they differ from the defaults for an OxCaml file.
    Floating-point operations are not fused ([-no-float-op-fusion]), and the
    passes of [-cfg-block-layout], [-cfg-merge-blocks],
    [-cfg-value-propagation-float], [-cfg-value-propagation-flow],
    [-cfg-copy-propagation] and [-align-loops] are enabled. The heap is not
    compacted before a unit is assembled ([-heap-reduction-threshold -1]), since
    the driver compiles many units in one process. A flag that [argv], the
    arguments of the command, sets or clears has its present value instead,
    which is the one that the command line gave it if the function is called
    once the command line has been read. A setting of [OCAMLPARAM] that is
    applied later, when a file is compiled, therefore does not replace it. *)

val implementation :
  (module Compiler_owee.Unix_intf.S) ->
  lcnf_to_cmm:lcnf_to_cmm ->
  backend_flags:Misc.ref_and_value list ->
  required_units:string list ->
  library_unit:bool ->
  source_file:string ->
  output_prefix:string ->
  unit
(** Compiles the LCNF file [source_file] to the [.cmx] file and the object file
    of the unit of [output_prefix]. The compiled interface of the unit must
    exist. The file is compiled with the flags set as [backend_flags] gives (see
    {!backend_flags}), and at the optimisation level [-O3] if neither the
    command line nor [OCAMLPARAM] gives a level. The unit is linked with the
    units named by [required_units], even if its code does not refer to them.
    [library_unit] is as for {!lcnf_to_cmm}. Raises {!Error}, reported at
    [source_file], if the file cannot be compiled with the options of the
    command, if the compiled interface of the unit does not exist or cannot be
    reached, or if the interface [Lean_from_lcnf] of the Lean runtime is not on
    the load path. Raises {!Lean_lookup.Error} if a lookup of {!Lean_lookup}
    fails: [Lean_runtime], unlike [Lean_from_lcnf], must be on the visible part
    of the load path. *)
