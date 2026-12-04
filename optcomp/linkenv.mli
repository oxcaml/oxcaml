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
    codegen_fingerprint : Codegen_variant.fingerprint;
    max_domains : int option;
    (* for shared libs *)
    dynunit : Cmxs_format.dynunit option
  }

(** The lower of two limits on the number of domains of a program
    ([-max-domains]), where [None] is no limit. What an invocation writes has
    the lowest limit of what it is made of and of the invocation itself: a pack
    and the startup file of a program for all their units, each unit of an
    archive or of a plugin for itself. *)
val min_max_domains : int option -> int option -> int option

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

(* Checks what an archive imports against what the files checked so far import
   and define. The units of the archive that the link uses are then checked one
   by one, with [check_consistency] (and no imports). *)
val check_library_consistency :
  t -> filepath -> Cmx_format.library_infos -> unit

val check_consistency :
  t -> unit:unit_link_info -> Import_info.t array -> Import_info.t array -> unit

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
  | Inconsistent_implementation of Compilation_unit.t * filepath * filepath
  | Multiple_definition of Compilation_unit.Name.t * filepath * filepath
  | Missing_cmx of filepath * Compilation_unit.t
  | Linking_error of int
  | Archiver_error of string
  | Metaprogramming_not_supported_by_backend of filepath
  | Requires_metaprogramming_without_flag of filepath
  | Inconsistent_codegen_variant of
      { unit_name : Compilation_unit.t;
        filename : filepath;
        saved : Codegen_variant.fingerprint;
        current : Codegen_variant.fingerprint
      }

exception Error of error
