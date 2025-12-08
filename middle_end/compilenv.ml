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

[@@@ocaml.warning "+a-4-9-40-41-42"]

open Config
open Cmx_format

module CU = Compilation_unit

type error =
    Not_a_unit_info of string
  | Corrupted_unit_info of string
  | Illegal_renaming of CU.t * CU.t * string

exception Error of error

type unit_infos_builder =
  { mutable uib_unit : Compilation_unit.t;
    mutable uib_defines: Compilation_unit.t list;
    mutable uib_imports_cmx: Import_info.t list;
    mutable uib_generic_fns: generic_fns;
    mutable uib_export_info: Flambda2_cmx.Flambda_cmx_format.raw option;
    uib_zero_alloc_info: Zero_alloc_info.t;
    mutable uib_force_link : bool;
    mutable uib_laws : Laws_data.Serializable.t File_sections.Idx.t option;
    mutable uib_requires_metaprogramming : bool;
    mutable uib_external_symbols : string list;
    mutable uib_lto_info :
      Flambda2_reaper.Lto_info.t File_sections.Idx.t option;
    uib_file_sections : File_sections.Builder.t;
  }

module Infos_table = CU.Tbl

let global_infos_table =
  (Infos_table.create 17 : unit_infos option Infos_table.t)

let reset_info_tables () =
  Infos_table.reset global_infos_table

module String = Misc.Stdlib.String

let cached_zero_alloc_info = Zero_alloc_info.create ()

let cache_zero_alloc_info c = Zero_alloc_info.merge c ~into:cached_zero_alloc_info

let current_unit =
<<<<<<< OxCaml
  { uib_unit = CU.dummy;
    uib_defines = [];
    uib_imports_cmx = [];
    uib_generic_fns = { curry_fun = []; apply_fun = []; send_fun = [] };
    uib_export_info = None;
    uib_zero_alloc_info = Zero_alloc_info.create ();
    uib_force_link = false;
    uib_laws = None;
    uib_requires_metaprogramming = false;
    uib_external_symbols = [];
    uib_lto_info = None;
    uib_file_sections = File_sections.Builder.create 0;
  }
||||||| Upstream OCaml
  { ui_name = "";
    ui_symbol = "";
    ui_defines = [];
    ui_imports_cmi = [];
    ui_imports_cmx = [];
    ui_curry_fun = [];
    ui_apply_fun = [];
    ui_send_fun = [];
    ui_force_link = false;
    ui_export_info = default_ui_export_info;
    ui_for_pack = None }
=======
  { ui_name = "";
    ui_symbol = "";
    ui_defines = [];
    ui_imports_cmi = [];
    ui_imports_cmx = [];
    ui_curry_fun = [];
    ui_apply_fun = [];
    ui_send_fun = [];
    ui_force_link = false;
    ui_export_info = default_ui_export_info;
    ui_for_pack = None;
    ui_need_stdlib = false }
>>>>>>> ocaml/ocaml#14244

let current_zero_alloc_info () = current_unit.uib_zero_alloc_info

let current_generic_fns () = current_unit.uib_generic_fns

let current_sections () = current_unit.uib_file_sections

let reset unit_info =
  let compilation_unit = Unit_info.modname unit_info in
  Infos_table.clear global_infos_table;
  Zero_alloc_info.reset cached_zero_alloc_info;
  Env.set_current_unit unit_info;
  current_unit.uib_unit <- compilation_unit;
  current_unit.uib_defines <- [compilation_unit];
  current_unit.uib_imports_cmx <- [];
  current_unit.uib_generic_fns <-
    { curry_fun = []; apply_fun = []; send_fun = [] };
  current_unit.uib_export_info <- None;
  Zero_alloc_info.reset current_unit.uib_zero_alloc_info;
  current_unit.uib_force_link <- !Clflags.link_everything;
  current_unit.uib_laws <- None;
  current_unit.uib_requires_metaprogramming <-
    !Clflags.requires_metaprogramming;
  current_unit.uib_external_symbols <- [];
  current_unit.uib_lto_info <- None;
  File_sections.Builder.clear current_unit.uib_file_sections

let set_laws laws =
  match Laws_data.serialize laws with
  | None -> ()
  | Some laws ->
    (* Adding a second section would leave the previous one unreachable. *)
    if Option.is_some current_unit.uib_laws then
      Misc.fatal_error "Compilenv.set_laws: laws already set for this unit";
    current_unit.uib_laws <-
      Some (File_sections.Builder.add current_unit.uib_file_sections laws)

<<<<<<< OxCaml
let record_external_symbols () =
  current_unit.uib_external_symbols <- (List.filter_map (fun prim ->
      if not (Primitive.native_name_is_external prim) then None
      else Some (Primitive.native_name prim))
      !Translmod.primitive_declarations)
||||||| Upstream OCaml
let unit_id_from_name name = Ident.create_persistent name

let make_symbol ?(unitname = current_unit.ui_symbol) idopt =
  let prefix = "caml" ^ unitname in
  match idopt with
  | None -> prefix
  | Some id -> concat_symbol prefix id

let current_unit_linkage_name () =
  Linkage_name.create (make_symbol ~unitname:current_unit.ui_symbol None)

let reset ?packname name =
  let packname =
    Option.map
      (Misc.replace_substring ~before:"."
         ~after:(String.make 1 symbol_separator))
      packname
  in
  Hashtbl.clear global_infos_table;
  Set_of_closures_id.Tbl.clear imported_sets_of_closures_table;
  let symbol = symbolname_for_pack packname name in
  current_unit.ui_name <- name;
  current_unit.ui_symbol <- symbol;
  current_unit.ui_defines <- [symbol];
  current_unit.ui_imports_cmi <- [];
  current_unit.ui_imports_cmx <- [];
  current_unit.ui_curry_fun <- [];
  current_unit.ui_apply_fun <- [];
  current_unit.ui_send_fun <- [];
  current_unit.ui_force_link <- !Clflags.link_everything;
  current_unit.ui_for_pack <- packname;
  Hashtbl.clear exported_constants;
  structured_constants := structured_constants_empty;
  current_unit.ui_export_info <- default_ui_export_info;
  merged_environment := Export_info.empty;
  Hashtbl.clear export_infos_table;
  let compilation_unit =
    Compilation_unit.create
      (Ident.create_persistent name)
      (current_unit_linkage_name ())
  in
  Compilation_unit.set_current compilation_unit

let current_unit_infos () =
  current_unit

let current_unit_name () =
  current_unit.ui_name
=======
let unit_id_from_name name = Ident.create_persistent name

let make_symbol ?(unitname = current_unit.ui_symbol) idopt =
  let prefix = "caml" ^ unitname in
  match idopt with
  | None -> prefix
  | Some id -> concat_symbol prefix id

let current_unit_linkage_name () =
  Linkage_name.create (make_symbol ~unitname:current_unit.ui_symbol None)

let reset ?packname name =
  let packname =
    Option.map
      (Misc.replace_substring ~before:"."
         ~after:(String.make 1 symbol_separator))
      packname
  in
  Hashtbl.clear global_infos_table;
  Set_of_closures_id.Tbl.clear imported_sets_of_closures_table;
  let symbol = symbolname_for_pack packname name in
  current_unit.ui_name <- name;
  current_unit.ui_symbol <- symbol;
  current_unit.ui_defines <- [symbol];
  current_unit.ui_imports_cmi <- [];
  current_unit.ui_imports_cmx <- [];
  current_unit.ui_curry_fun <- [];
  current_unit.ui_apply_fun <- [];
  current_unit.ui_send_fun <- [];
  current_unit.ui_force_link <- !Clflags.link_everything;
  current_unit.ui_for_pack <- packname;
  current_unit.ui_need_stdlib <- false;
  Hashtbl.clear exported_constants;
  structured_constants := structured_constants_empty;
  current_unit.ui_export_info <- default_ui_export_info;
  merged_environment := Export_info.empty;
  Hashtbl.clear export_infos_table;
  let compilation_unit =
    Compilation_unit.create
      (Ident.create_persistent name)
      (current_unit_linkage_name ())
  in
  Compilation_unit.set_current compilation_unit

let current_unit_infos () =
  current_unit

let current_unit_name () =
  current_unit.ui_name
>>>>>>> ocaml/ocaml#14244

let read_unit_info filename =
  let ic = open_in_bin filename in
  try
    let buffer = really_input_string ic (String.length cmx_magic_number) in
    if buffer <> cmx_magic_number then begin
      close_in ic;
      raise(Error(Not_a_unit_info filename))
    end;
    let uir = (input_value ic : unit_infos_raw) in
    let first_section_offset = pos_in ic in
    seek_in ic (first_section_offset + uir.uir_sections_length);
    let crc = Digest.input ic in
    (* This consumes the channel *)
    let sections = File_sections.create uir.uir_section_toc filename ic ~first_section_offset in
    let ui = {
      ui_unit = uir.uir_unit;
      ui_defines = uir.uir_defines;
      ui_format = uir.uir_format;
      ui_imports_cmi = uir.uir_imports_cmi |> Array.to_list;
      ui_imports_cmx = uir.uir_imports_cmx |> Array.to_list;
      ui_quoted_cmi = uir.uir_quoted_cmi |> Array.to_list;
      ui_quoted_cmx = uir.uir_quoted_cmx |> Array.to_list;
      ui_generic_fns = uir.uir_generic_fns;
      ui_export_info = uir.uir_export_info;
      ui_zero_alloc_info = Zero_alloc_info.of_raw uir.uir_zero_alloc_info;
      ui_force_link = uir.uir_force_link;
      ui_laws = uir.uir_laws;
      ui_requires_metaprogramming = uir.uir_requires_metaprogramming;
      ui_external_symbols = uir.uir_external_symbols |> Array.to_list;
      ui_static_data = uir.uir_static_data;
      ui_lto_info = uir.uir_lto_info;
      ui_file_sections = sections;
    }
    in
    (ui, crc)
  with End_of_file | Failure _ ->
    close_in ic;
    raise(Error(Corrupted_unit_info(filename)))

let read_library_info filename =
  let ic = open_in_bin filename in
  try
    let buffer = really_input_string ic (String.length cmxa_magic_number) in
    if buffer <> cmxa_magic_number then
      raise(Error(Not_a_unit_info filename));
    let infos = (input_value ic : library_infos) in
    close_in ic;
    infos
  with End_of_file | Failure _ ->
    close_in ic;
    raise(Error(Corrupted_unit_info(filename)))


(* Read and cache info on global identifiers *)

let equal_args arg1 arg2 =
  let ({ param = name1; value = value1 } : CU.argument) = arg1 in
  let ({ param = name2; value = value2 } : CU.argument) = arg2 in
  CU.Name.equal name1 name2 && CU.equal value1 value2

let equal_up_to_pack_prefix cu1 cu2 =
  CU.Name.equal (CU.name cu1) (CU.name cu2)
  && List.equal equal_args (CU.instance_arguments cu1) (CU.instance_arguments cu2)

let get_export_info infos =
  Option.map
    (fun export_info ->
      Profile.record_call ~accumulate:true "cmx_from_raw" (fun () ->
      Flambda2_cmx.Flambda_cmx_format.from_raw
        ~sections:infos.ui_file_sections
        export_info))
    infos.ui_export_info

let get_unit comp_unit =
  (* If this fails, it likely means that someone didn't call
     [CU.which_cmx_file]. *)
  assert (CU.can_access_cmx_file comp_unit ~accessed_by:current_unit.uib_unit);
  (* CR lmaurer: Surely this should just compare [comp_unit] to
     [current_unit.ui_unit], but doing so seems to break Closure. We should fix
     that. *)
  if equal_up_to_pack_prefix comp_unit current_unit.uib_unit
  then
    Misc.fatal_error
      "get_unit: unable to get unit_info for current unit";
  try
    Infos_table.find global_infos_table comp_unit
  with Not_found ->
    let (infos, crc) =
      if Env.is_imported_opaque (CU.name comp_unit) then (None, None)
      else begin
        let missing_extension =
          match Clflags.jsir_target () with
          | None -> "cmx"
          | Some Js -> "cmx-js"
          | Some Wasm -> "cmx-wasm"
        in
        try
          let filename =
            Load_path.find_normalized
              (CU.base_filename comp_unit ^ "." ^ missing_extension) in
          let (ui, crc) = read_unit_info filename in
          if not (CU.equal ui.ui_unit comp_unit) then
            raise(Error(Illegal_renaming(comp_unit, ui.ui_unit, filename)));
          cache_zero_alloc_info ui.ui_zero_alloc_info;
          (Some ui, Some crc)
        with Not_found ->
          let warn =
            Warnings.No_cmx_file
              { missing_extension
              ; module_name = CU.full_path_as_string comp_unit }
          in
          Location.prerr_warning Location.none warn;
          (None, None)
        end
    in
    let import = Import_info.create_normal comp_unit ~crc in
    current_unit.uib_imports_cmx <- import :: current_unit.uib_imports_cmx;
    Infos_table.add global_infos_table comp_unit infos;
    infos

let get_unit_export_info comp_unit =
  Option.bind (get_unit comp_unit) get_export_info

let get_static_data comp_unit =
  Option.map
    (fun ui ->
      Slambda.CU_data.read ui.ui_static_data ~sections:ui.ui_file_sections)
    (get_unit comp_unit)

let which_cmx_file comp_unit =
  CU.which_cmx_file comp_unit ~accessed_by:(Current_unit.get_cu_exn ())

let get_global_export_info comp_unit =
  get_unit_export_info (which_cmx_file comp_unit)

let cache_unit_info ui =
  cache_zero_alloc_info ui.ui_zero_alloc_info;
  Infos_table.add global_infos_table ui.ui_unit (Some ui)

<<<<<<< OxCaml
(* Exporting cross-module information *)
||||||| Upstream OCaml
(* Return the approximation of a global identifier *)

let get_clambda_approx ui =
  assert(not Config.flambda);
  match ui.ui_export_info with
  | Flambda _ -> assert false
  | Clambda approx -> approx

let toplevel_approx :
  (string, Clambda.value_approximation) Hashtbl.t = Hashtbl.create 16

let record_global_approx_toplevel () =
  Hashtbl.add toplevel_approx current_unit.ui_name
    (get_clambda_approx current_unit)

let global_approx id =
  if Ident.is_predef id then Clambda.Value_unknown
  else try Hashtbl.find toplevel_approx (Ident.name id)
  with Not_found ->
    match get_global_info id with
      | None -> Clambda.Value_unknown
      | Some ui -> get_clambda_approx ui

(* Return the symbol used to refer to a global identifier *)

let symbol_for_global id =
  if Ident.is_predef id then
    "caml_exn_" ^ Ident.name id
  else begin
    let unitname = Ident.name id in
    match
      try ignore (Hashtbl.find toplevel_approx unitname); None
      with Not_found -> get_global_info id
    with
    | None -> make_symbol ~unitname:(Ident.name id) None
    | Some ui -> make_symbol ~unitname:ui.ui_symbol None
  end

(* Register the approximation of the module being compiled *)

let unit_for_global id =
  let sym_label = Linkage_name.create (symbol_for_global id) in
  Compilation_unit.create id sym_label

let predefined_exception_compilation_unit =
  Compilation_unit.create (Ident.create_persistent "__dummy__")
    (Linkage_name.create "__dummy__")

let is_predefined_exception sym =
  Compilation_unit.equal
    predefined_exception_compilation_unit
    (Symbol.compilation_unit sym)

let symbol_for_global' id =
  let sym_label = Linkage_name.create (symbol_for_global id) in
  if Ident.is_predef id then
    Symbol.of_global_linkage predefined_exception_compilation_unit sym_label
  else
    Symbol.of_global_linkage (unit_for_global id) sym_label

let set_global_approx approx =
  assert(not Config.flambda);
  current_unit.ui_export_info <- Clambda approx

(* Exporting and importing cross module information *)

let get_flambda_export_info ui =
  assert(Config.flambda);
  match ui.ui_export_info with
  | Clambda _ -> assert false
  | Flambda ei -> ei
=======
(* Return the approximation of a global identifier *)

let get_clambda_approx ui =
  assert(not Config.flambda);
  match ui.ui_export_info with
  | Flambda _ -> assert false
  | Clambda approx -> approx

let toplevel_approx :
  (string, Clambda.value_approximation) Hashtbl.t = Hashtbl.create 16

let record_global_approx_toplevel () =
  Hashtbl.add toplevel_approx current_unit.ui_name
    (get_clambda_approx current_unit)

let global_approx id =
  if Ident.is_predef id then Clambda.Value_unknown
  else try Hashtbl.find toplevel_approx (Ident.name id)
  with Not_found ->
    match get_global_info id with
      | None -> Clambda.Value_unknown
      | Some ui -> get_clambda_approx ui

(* The name of the symbol defined globally for %standard_library_default *)
let stdlib_symbol_name = Ident.create_persistent "caml_standard_library_nat"

(* Return the symbol used to refer to a global identifier *)

let symbol_for_global id =
  if Ident.is_predef id then
    "caml_exn_" ^ Ident.name id
  else if Ident.same stdlib_symbol_name id then
    Ident.name id
  else begin
    let unitname = Ident.name id in
    match
      try ignore (Hashtbl.find toplevel_approx unitname); None
      with Not_found -> get_global_info id
    with
    | None -> make_symbol ~unitname:(Ident.name id) None
    | Some ui -> make_symbol ~unitname:ui.ui_symbol None
  end

(* Register the approximation of the module being compiled *)

let unit_for_global id =
  let sym_label = Linkage_name.create (symbol_for_global id) in
  Compilation_unit.create id sym_label

let predefined_exception_compilation_unit =
  Compilation_unit.create (Ident.create_persistent "__dummy__")
    (Linkage_name.create "__dummy__")

let is_predefined_exception sym =
  Compilation_unit.equal
    predefined_exception_compilation_unit
    (Symbol.compilation_unit sym)

let symbol_for_global' id =
  let sym_label = Linkage_name.create (symbol_for_global id) in
  if Ident.is_predef id || Ident.same stdlib_symbol_name id then
    Symbol.of_global_linkage predefined_exception_compilation_unit sym_label
  else
    Symbol.of_global_linkage (unit_for_global id) sym_label

let set_global_approx approx =
  assert(not Config.flambda);
  current_unit.ui_export_info <- Clambda approx

(* Exporting and importing cross module information *)

let get_flambda_export_info ui =
  assert(Config.flambda);
  match ui.ui_export_info with
  | Clambda _ -> assert false
  | Flambda ei -> ei
>>>>>>> ocaml/ocaml#14244

let set_export_info export_info =
  current_unit.uib_export_info <- Some export_info

let set_lto_info lto_info =
  current_unit.uib_lto_info <- Some
    (File_sections.Builder.add current_unit.uib_file_sections lto_info)

(* Record that a currying function or application function is needed *)

let need_curry_fun kind arity result =
  let fns = current_unit.uib_generic_fns in
  if not (List.mem (kind, arity, result) fns.curry_fun) then
    current_unit.uib_generic_fns <-
      { fns with curry_fun = (kind, arity, result) :: fns.curry_fun }

let need_apply_fun arity result mode =
  assert(List.compare_length_with arity 0 > 0);
  let fns = current_unit.uib_generic_fns in
  if not (List.mem (arity, result, mode) fns.apply_fun) then
    current_unit.uib_generic_fns <-
      { fns with apply_fun = (arity, result, mode) :: fns.apply_fun }

let need_send_fun arity result mode =
  let fns = current_unit.uib_generic_fns in
  if not (List.mem (arity, result, mode) fns.send_fun) then
    current_unit.uib_generic_fns <-
      { fns with send_fun = (arity, result, mode) :: fns.send_fun }

(* Record that caml_standard_library_nat is needed *)

let need_stdlib_location () =
  current_unit.ui_need_stdlib <- true

(* Write the description of the current unit *)

(* CR mshinwell: let's think about this later, quadratic algorithm

let ensure_sharing_between_cmi_and_cmx_imports cmi_imports cmx_imports =
  (* If a [CU.t] in the .cmx imports also occurs in the .cmi imports, use
     the one in the .cmi imports, to increase sharing.  (Such a [CU.t] in
     the .cmi imports may already have part of its value shared with the
     first [CU.Name.t] component in the .cmi imports, c.f.
     [Persistent_env.ensure_crc_sharing], so it's best to pick this [CU.t].) *)
  List.map (fun ((comp_unit, crc) as import) ->
      match
        List.find_map (function
            | _, None -> None
            | _, Some (comp_unit', _) ->
              if CU.equal comp_unit comp_unit' then Some comp_unit'
              else None)
          cmi_imports
      with
      | None -> import
      | Some comp_unit -> comp_unit, crc)
    cmx_imports
*)

let write_unit_info info filename =
  let serialized_sections, toc, total_length =
    File_sections.serialize info.ui_file_sections
  in
  let raw_info = {
    uir_unit = info.ui_unit;
    uir_defines = info.ui_defines;
    uir_imports_cmi = Array.of_list info.ui_imports_cmi;
    uir_imports_cmx = Array.of_list info.ui_imports_cmx;
    uir_quoted_cmi = Array.of_list info.ui_quoted_cmi;
    uir_quoted_cmx = Array.of_list info.ui_quoted_cmx;
    uir_format = info.ui_format;
    uir_generic_fns = info.ui_generic_fns;
    uir_export_info = info.ui_export_info;
    uir_zero_alloc_info = Zero_alloc_info.to_raw info.ui_zero_alloc_info;
    uir_force_link = info.ui_force_link;
    uir_laws = info.ui_laws;
    uir_requires_metaprogramming = info.ui_requires_metaprogramming;
    uir_section_toc = toc;
    uir_external_symbols = Array.of_list info.ui_external_symbols;
    uir_static_data = info.ui_static_data;
    uir_lto_info = info.ui_lto_info;
    uir_sections_length = total_length;
  } in
  Misc.protect_output_to_file filename (fun oc ->
  output_string oc cmx_magic_number;
  output_value oc raw_info;
  Array.iter (fun v -> output_string oc v) serialized_sections;
  flush oc;
  let crc = Digest.file filename in
  Digest.output oc crc)

let build_unit_info ~main_module_block_format ~static_data =
  let quoted_intfs = Env.quoted_intfs () in
  let quoted_intfs_and_deps = Env.loaded_transitive_dependencies quoted_intfs in
  let static_data =
    Slambda.CU_data.write
      ~sections:current_unit.uib_file_sections
      static_data
  in
  (* We could have [set_main_module_block_format] instead of passing it in as
     an argument but, unlike most of the state that this module keeps track
     of, it's not a value that gets accumulated over time, it just gets
     computed once. (Arguably we should remove [set_export_info] by the same
     reasoning.) *)
  { ui_unit = current_unit.uib_unit;
    ui_defines = current_unit.uib_defines;
    ui_imports_cmi = Env.imports();
    ui_imports_cmx = current_unit.uib_imports_cmx;
    ui_quoted_cmi = CU.Name.Set.to_list quoted_intfs_and_deps;
    ui_quoted_cmx = CU.Set.to_list (Env.quoted_impls ());
    ui_format = main_module_block_format;
    ui_generic_fns = current_unit.uib_generic_fns;
    ui_export_info = current_unit.uib_export_info;
    ui_zero_alloc_info = current_unit.uib_zero_alloc_info;
    ui_force_link = current_unit.uib_force_link;
    ui_laws = current_unit.uib_laws;
    ui_requires_metaprogramming = current_unit.uib_requires_metaprogramming;
    ui_static_data = static_data;
    ui_external_symbols = current_unit.uib_external_symbols;
    ui_lto_info = current_unit.uib_lto_info;
    ui_file_sections =
      File_sections.Builder.build current_unit.uib_file_sections;
  }

let save_unit_info filename ~main_module_block_format ~static_data =
  let current_unit =
    build_unit_info ~main_module_block_format ~static_data
  in
  write_unit_info current_unit filename

let new_const_symbol () =
  Current_unit.symbol_for_new_const ()
  |> Symbol.linkage_name
  |> Linkage_name.to_string

let require_global global_ident =
  if equal_up_to_pack_prefix global_ident current_unit.uib_unit
  then ()
  else
    ignore
      (get_global_export_info global_ident
       : Flambda2_cmx.Flambda_cmx_format.t option)

(* Error report *)

open Format_doc

let report_error_doc ppf = function
  | Not_a_unit_info filename ->
      fprintf ppf "%a@ is not a compilation unit description."
        Location.Doc.quoted_filename filename
  | Corrupted_unit_info filename ->
      fprintf ppf "Corrupted compilation unit description@ %a"
       Location.Doc.quoted_filename filename
  | Illegal_renaming(name, modname, filename) ->
      fprintf ppf "%a@ contains the description for unit\
                   @ %a when %a was expected"
        Location.Doc.quoted_filename filename
        CU.print_as_inline_code name
        CU.print_as_inline_code modname

let () =
  Location.register_error_of_exn
    (function
      | Error err -> Some (Location.error_of_printer_file report_error_doc err)
      | _ -> None
    )

let report_error = Format_doc.compat report_error_doc
