(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Misc

(* Link .cmo files and produce a bytecode executable. *)

module Dep : Set.OrderedType with
  type t = Compilation_unit.t * Compilation_unit.t
module DepSet : Set.S with type elt = Dep.t

val link : filepath list -> filepath -> unit
val reset : unit -> unit

(* Checks the interface imports of the unit against those seen so far. An
   import with a recorded location leaves the imports of its .cmi to be
   checked: if [resolve], they are, loading the .cmi from that location, or
   from the load path under [-ignore-persistent-deps]. Returns the imports of
   the unit, where those resolved are replaced by the imports they stand for,
   none of which has a recorded location. *)
val check_consistency:
  resolve:bool -> filepath -> Cmo_format.compilation_unit_descr
  -> Import_info.t array

val linkdeps_unit :
  Linkdeps.t -> filename:string -> Cmo_format.compilation_unit_descr -> unit

val extract_crc_interfaces: unit -> Import_info.t list

type error =
  | File_not_found of filepath
  | Not_an_object_file of filepath
  | Wrong_object_name of filepath
  | Symbol_error of filepath * Symtable.error
  | Inconsistent_import of Compilation_unit.Name.t * filepath * filepath
  | Pending_imports of filepath * Compilation_unit.Name.t
  | Recorded_cmi_not_found of Compilation_unit.Name.t * filepath
  | Persistent_deps_when_linking
  | Custom_runtime
  | File_exists of filepath
  | Cannot_open_dll of filepath
  | Camlheader of string * filepath
  | Link_error of Linkdeps.error
  | Needs_custom_runtime of filepath

exception Error of error

val report_error: error Format_doc.format_printer
val report_error_doc: error Format_doc.printer
