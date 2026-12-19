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

open Format
open Cmx_format
open Compilenv

type emit = Compile_common.info -> unit

(** A compilation unit translated to JSIR. *)
type jsir_program =
  { program : Jsoo_imports.Code.program;
    imported_compilation_units : Compilation_unit.Set.t;
        (** The compilation units whose toplevel module block or symbols
            [program] reads from js_of_ocaml's symbol tables. *)
    symbol_imports :
      (Jsoo_imports.Code.Var.t * Jsoo_imports.Code.Linkage_name.t) list;
        (** The variables bound at the start of the entry block of [program] to
            the symbols of other compilation units, by linkage name. *)
    symbol_exports :
      (Jsoo_imports.Code.Linkage_name.t * Jsoo_imports.Code.Var.t) list
        (** The symbols other compilation units may fetch from [program], by
            linkage name, with the variables holding their values. *)
  }

module type Flambda2 = sig
  val lambda_to_cmm :
    ppf_dump:Format.formatter ->
    prefixname:string ->
    machine_width:Target_system.Machine_width.t ->
    keep_symbol_tables:bool ->
    Lambda.program ->
    Cmm.phrase list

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

  val lambda_to_jsir :
    ppf_dump:Format.formatter ->
    prefixname:string ->
    keep_symbol_tables:bool ->
    Lambda.program ->
    jsir_program

  (** Link the JSIR of compilation units, given in initialisation order, into
      the JSIR of a whole program. Module blocks are only registered with the
      runtime if [register_globals]. *)
  val link_jsir :
    register_globals:bool ->
    Jsoo_imports.Code.jsir_file list ->
    Jsoo_imports.Code.program
end

module type File_extensions = sig
  (** File extensions include exactly one dot, so they can be added with regular
      string append, and removed by Filename.strip_extension *)

  val ext_obj : string

  val ext_lib : string

  val ext_flambda_obj : string

  val ext_flambda_lib : string

  (** Name of executable produced by linking if none is given with -o, e.g.
      [a.out] under Unix. *)
  val default_executable_name : string
end

module type Backend = sig
  val backend : Compile_common.opt_backend

  val supports_metaprogramming : bool

  val link_shared :
    string list ->
    string ->
    genfns:Generic_fns.Tbl.t ->
    units_tolink:Linkenv.unit_link_info list ->
    ppf_dump:Format.formatter ->
    unit

  val link :
    Linkenv.t ->
    Linkenv.objfile_to_link list ->
    string ->
    cached_genfns_imports:Generic_fns.Partition.Set.t ->
    genfns:Generic_fns.Tbl.t ->
    units_tolink:Linkenv.unit_link_info list ->
    uses_eval:bool ->
    quoted_cmi:Compilation_unit.Name.Set.t ->
    quoted_cmx:Compilation_unit.Set.t ->
    ppf_dump:Format.formatter ->
    unit

  val link_partial : string -> string list -> unit

  val create_archive : string -> string list -> unit

  val compile_implementation :
    keep_symbol_tables:bool ->
    sourcefile:string option ->
    prefixname:string ->
    ppf_dump:Format.formatter ->
    Lambda.program ->
    unit

  (** Compile a file of Lean's LCNF code, if the backend can, returning the
      format of the resulting module block. *)
  val compile_lcnf :
    (keep_symbol_tables:bool ->
    source_file:string ->
    prefixname:string ->
    ppf_dump:Format.formatter ->
    compilation_unit:Compilation_unit.t ->
    Lambda.main_module_block_format)
    option

  val emit : emit option

  (** This function is side-effect free. *)
  val support_files_for_eval : unit -> string list

  (** This function may have the side effect of updating the load path. *)
  val set_load_path_for_eval : unit -> unit

  include File_extensions
end
