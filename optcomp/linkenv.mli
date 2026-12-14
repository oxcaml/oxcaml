(******************************************************************************
 *                                  OxCaml                                    *
 *                        Jacob Van Buren, Jane Street                        *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2025 Jane Street Group LLC                                   *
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

module CU := Compilation_unit

type filepath := string

type unit_link_info =
  { name : Compilation_unit.t;
    defines : Compilation_unit.t list;
    file_name : string;
    crc : Digest.t;
    imports_cmx : Import_info.t list;
    need_stdlib : bool;
    (* for shared libs *)
    dynunit : Cmxs_format.dynunit option
  }

(** An object file or archive to pass to the linker, together with the
    compilation units it contributes to the link (for an archive, only the units
    of its required members). *)
type objfile_to_link =
  { path : string;
    units : Compilation_unit.t list
  }

(** Values of type [t] are mutable structures. *)
type t

val create : unit -> t

val extract_crc_interfaces : t -> Import_info.t list

val extract_crc_implementations : t -> Import_info.t list

val lib_ccopts : t -> string list

val lib_ccobjs : t -> filepath list

val make_globals_map :
  t ->
  unit_link_info list ->
  (CU.t * Digest.t option * Digest.t option * Symbol.t list) list

val add_ccobjs : t -> filepath -> Cmx_format.library_infos -> unit

val is_required : t -> Compilation_unit.t -> bool

val add_required : t -> filepath * CU.Name.t option -> Import_info.t -> unit

val remove_required : t -> CU.t -> unit

val add_quoted_cmi : t -> CU.Name.t list -> unit

val add_quoted_cmx : t -> CU.t list -> unit

val get_quoted_cmi : t -> CU.Name.Set.t

val get_quoted_cmx : t -> CU.Set.t

val extract_missing_globals : t -> (CU.t * filepath list) list

(** Checks the given interface imports against those seen so far. An import with
    a recorded location leaves the imports of its .cmi to be checked: if
    [resolve], they are, loading the .cmi from that location, or from the load
    path under [-ignore-persistent-deps]. Returns the imports, where those
    resolved are replaced by the imports they stand for, none of which has a
    recorded location. *)
val check_cmi_consistency :
  t -> resolve:bool -> filepath -> Import_info.t array -> Import_info.t array

val check_cmx_consistency : t -> filepath -> Import_info.t array -> unit

(** Returns the interface imports as [check_cmi_consistency] does. *)
val check_consistency :
  t ->
  resolve:bool ->
  unit:unit_link_info ->
  Import_info.t array ->
  Import_info.t array ->
  Import_info.t array

type error =
  | File_not_found of filepath
    (* The link input [requested_filename] (a [.cmx] or [.cmxa]) was resolved
       through a manifest entry (see [-I-manifest]), but its accompanying object
       file [object_filename] has no manifest entry and was not found in the
       load path. *)
  | Companion_object_file_not_found_via_manifest of
      { object_filename : filepath;
        requested_filename : filepath
      }
  | Not_an_object_file of filepath
  | Missing_implementations of (Compilation_unit.t * string list) list
  | Inconsistent_interface of Compilation_unit.Name.t * filepath * filepath
  | Pending_imports of filepath * Compilation_unit.Name.t
  | Recorded_cmi_not_found of Compilation_unit.Name.t * filepath
  | Persistent_deps_when_linking
  | Inconsistent_implementation of Compilation_unit.t * filepath * filepath
  | Multiple_definition of Compilation_unit.Name.t * filepath * filepath
  | Missing_cmx of filepath * Compilation_unit.t
  | Linking_error of int
  | Archiver_error of string
  | Metaprogramming_not_supported_by_backend of filepath
  | Requires_metaprogramming_without_flag of filepath

exception Error of error
