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

(* Format of .cmx and .cmxa files *)

open Misc

(* Each .o file has a matching .cmx file that provides the following infos
   on the compilation unit:
     - list of other units imported, with MD5s of their .cmx files
     - approximation of the structure implemented
       (includes descriptions of known functions: arity and direct entry
        points)
     - list of currying functions and application functions needed
   The .cmx file contains these infos (as an externed record) plus a MD5
   of these infos *)

(* The type of one word (or one register, for floats and vectors) of an
   argument or result of a generic function: caml_curry, caml_apply or
   caml_send. Unlike [Cmm.machtype_component], it does not distinguish between
   OCaml values, so that e.g. a polymorphic function and a call site that
   passes it an [int] share one generic function. *)
module Stub_type : sig
  type t =
    | Val  (* Any OCaml value *)
    | Naked_int64
    | Float
    | Float32
    | Vec128
    | Vec256
    | Vec512
    | Mask
end

(* An argument or result of a generic function is an array of [Stub_type.t],
   with more than one element if it is an unboxed product. *)
type stub_layout := Stub_type.t array

type return_mode =
  | Not_alloc_stack
  | Maybe_alloc_stack

type apply_fn := stub_layout list * stub_layout * return_mode

(* Curry/apply/send functions *)
type generic_fns =
  { curry_fun: (Lambda.function_kind * stub_layout list * stub_layout) list;
    apply_fun: apply_fn list;
    send_fun: apply_fn list }

type unit_infos =
  { ui_unit: Compilation_unit.t;  (* Compilation unit implemented *)
    ui_defines: Compilation_unit.t list;
                                  (* All compilation units in the
                                     .cmx file (i.e. [ui_unit] and
                                     any produced via [Asmpackager]) *)
    ui_imports_cmi: Import_info.t list;
                                  (* Interfaces imported *)
    ui_imports_cmx: Import_info.t list;
                                  (* Infos imported *)
    mutable ui_quoted_cmi: Compilation_unit.Name.t list;
                                  (* Interfaces that are used in quotes *)
    mutable ui_quoted_cmx: Compilation_unit.t list;
                                  (* Implementations that are used in quotes *)
    ui_format: Lambda.main_module_block_format;
                                  (* Structure of the main module block *)
    ui_generic_fns: generic_fns;  (* Generic functions needed *)
    ui_export_info: Flambda2_cmx.Flambda_cmx_format.raw option;
    ui_zero_alloc_info: Zero_alloc_info.t;
    ui_force_link: bool;          (* Always linked *)
    ui_laws: Laws_data.Serializable.t File_sections.Idx.t option;
                                  (* Section containing the laws data of the
                                     unit, absent if it records none *)
    ui_requires_metaprogramming: bool;
                                  (* Requires metaprogramming libs *)
    ui_external_symbols: string list; (* Set of external symbols *)
    ui_static_data: Slambda.CU_data.raw;
                                  (* Compile-time data of the unit's main module
                                     block, as produced by [Slambda.eval]. *)
    ui_lto_info:
      Flambda2_reaper.Lto_info.t File_sections.Idx.t option;
                                  (* Section containing LTO information
                                     (see [Flambda2_reaper.Lto_info]),
                                     present iff compiled with -lto-support *)
    ui_file_sections: File_sections.t;
    ui_need_stdlib: bool;         (* caml_standard_library_nat needed *)
  }

type unit_infos_raw =
  { uir_unit: Compilation_unit.t;
    uir_defines: Compilation_unit.t list;
    uir_imports_cmi: Import_info.t array;
    uir_imports_cmx: Import_info.t array;
    uir_quoted_cmi: Compilation_unit.Name.t array;
    uir_quoted_cmx: Compilation_unit.t array;
    uir_format: Lambda.main_module_block_format;
    uir_generic_fns: generic_fns;
    uir_export_info: Flambda2_cmx.Flambda_cmx_format.raw option;
    uir_zero_alloc_info: Zero_alloc_info.Raw.t;
    uir_force_link: bool;
    uir_laws: Laws_data.Serializable.t File_sections.Idx.t option;
    uir_requires_metaprogramming: bool;
    uir_section_toc: int array;    (* Byte offsets of sections in .cmx
                                      relative to byte immediately after
                                      this record *)
    uir_external_symbols: string array;
    uir_static_data: Slambda.CU_data.raw;
    uir_lto_info:
      Flambda2_reaper.Lto_info.t File_sections.Idx.t option;
    uir_sections_length: int;      (* Byte length of all sections *)
    uir_need_stdlib: bool;         (* caml_standard_library_nat needed *)
  }

(* Each .a library has a matching .cmxa file that provides the following
   infos on the library: *)

type lib_unit_info =
  { li_name: Compilation_unit.t;
    li_crc: Digest.t;
    li_defines: Compilation_unit.t list;
    li_force_link: bool;
    li_imports_cmi : Bitmap.t;  (* subset of lib_imports_cmi *)
    li_imports_cmx : Bitmap.t;  (* subset of lib_imports_cmx *)
    li_quoted_cmi : Bitmap.t;   (* subset of lib_quoted_cmi *)
    li_quoted_cmx : Bitmap.t;   (* subset of lib_quoted_cmx *)
    li_external_symbols: string array;
    li_need_stdlib: bool;       (* caml_standard_library_nat needed *)
  }

type library_infos =
  { lib_imports_cmi: Import_info.t array;
    lib_imports_cmx: Import_info.t array;
    lib_quoted_cmi: Compilation_unit.Name.t array;
    lib_quoted_cmx: Compilation_unit.t array;
    lib_units: lib_unit_info list;
    lib_generic_fns: generic_fns;
    lib_requires_metaprogramming: bool;  (* OR of all units *)
    (* In the following fields the lists are reversed with respect to
       how they end up being used on the command line. *)
    lib_ccobjs: string list;            (* C object files needed *)
    lib_ccopts: string list }           (* Extra opts to C compiler *)
