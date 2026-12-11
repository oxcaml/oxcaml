(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                   Fabrice Le Fessant, INRIA Saclay                     *)
(*                                                                        *)
(*   Copyright 2012 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Misc

type pers_flags =
  | Rectypes
  | Alerts of alerts
  | Opaque

type kind =
  | Normal of {
      cmi_impl : Compilation_unit.t;
        (* If this module takes parameters, [cmi_impl] will be the functor that
           generates instances *)
      cmi_arg_signature : Types.arg_signature option;
    }
  | Parameter

type 'sg cmi_infos_generic = {
    cmi_name : Compilation_unit.Name.t;
    cmi_kind : kind;
    cmi_globals : Global_module.With_precision.t array;
    cmi_sign : 'sg * Mode.Staticity.Const.t;
    cmi_params : Global_module.Parameter_name.t list;
    cmi_crc : Digest.t;
      (* The crc of the interface itself; [dummy_crc] until it is written,
         and ignored by [output_cmi]. *)
    cmi_crcs : Import_info.t array;
      (* The crcs of the imported interfaces. *)
    cmi_exports : Compilation_unit.Name.Set.t;
      (* The export table: the compilation units, other than this one, that
         [cmi_sign], [cmi_kind] or [cmi_params] refer to. Using this interface
         can lead to reading their interfaces. *)
    cmi_flags : pers_flags list;
}

(* A placeholder for the [cmi_crc] of an interface not written yet. *)
val dummy_crc : Digest.t

type cmi_infos_lazy = Subst.Lazy.signature cmi_infos_generic
type cmi_infos = Types.signature cmi_infos_generic

(* write the magic + the cmi information *)
val output_cmi : string -> out_channel -> cmi_infos_lazy -> Digest.t

(* read the cmi information (the magic is supposed to have already been read) *)
val input_cmi : in_channel -> cmi_infos
val input_cmi_lazy : in_channel -> cmi_infos_lazy

(* read a cmi from a filename, checking the magic *)
val read_cmi : string -> cmi_infos
val read_cmi_lazy : string -> cmi_infos_lazy

(* Error report *)

type error =
  | Not_an_interface of filepath
  | Wrong_version_interface of filepath * string
  | Corrupted_interface of filepath

exception Error of error

val report_error: error Format_doc.format_printer
val report_error_doc: error Format_doc.printer
