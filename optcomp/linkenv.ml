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

open Cmx_format
module CU = Compilation_unit

type filepath = string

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

type objfile_to_link =
  { path : string;
    units : Compilation_unit.t list
  }

module Cmi_consistbl = Consistbl.Make (CU.Name) (Unit)
module Cmx_consistbl = Consistbl.Make (CU) (Unit)

type error =
  | File_not_found of filepath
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

type t =
  { crc_interfaces : Cmi_consistbl.t;
    crc_implementations : Cmx_consistbl.t;
    mutable implementations : CU.Set.t;
    mutable cmx_required : CU.Set.t;
    interfaces : unit CU.Name.Tbl.t;
    (* An import with a recorded location leaves the imports of its .cmi to be
       checked. Once they are, it stands for the imports in
       [resolved_pending_imports]: itself and the imports of its .cmi, none of
       which has a recorded location. Those left as they are have their location
       in [unresolved_pending_imports]. *)
    resolved_pending_imports : Import_info.t CU.Name.Map.t CU.Name.Tbl.t;
    unresolved_pending_imports : filepath CU.Name.Tbl.t;
    implementations_defined : string CU.Tbl.t;
    mutable quoted_cmi : CU.Name.Set.t;
    mutable quoted_cmx : CU.Set.t;
    mutable lib_ccobjs : filepath list;
    mutable lib_ccopts : string list;
    missing_globals : (CU.t, (string * CU.Name.t option) list ref) Hashtbl.t
  }

let create () =
  let quoted_cmi, quoted_cmx =
    if !Clflags.nopervasives
    then CU.Name.Set.empty, CU.Set.empty
    else
      ( CU.Name.Set.singleton (CU.Name.of_string "Stdlib"),
        CU.Set.singleton (CU.of_string "Stdlib") )
  in
  { crc_interfaces = Cmi_consistbl.create ();
    crc_implementations = Cmx_consistbl.create ();
    implementations = CU.Set.empty;
    cmx_required = CU.Set.empty;
    interfaces = CU.Name.Tbl.create 100;
    resolved_pending_imports = CU.Name.Tbl.create 17;
    unresolved_pending_imports = CU.Name.Tbl.create 17;
    implementations_defined = CU.Tbl.create 100;
    quoted_cmi;
    quoted_cmx;
    lib_ccobjs = [];
    lib_ccopts = [];
    missing_globals = Hashtbl.create 17
  }

(* Globals for quotations *)

let add_quoted_cmi t cus =
  t.quoted_cmi
    <- List.fold_left (fun cus cu -> CU.Name.Set.add cu cus) t.quoted_cmi cus

let add_quoted_cmx t cus =
  t.quoted_cmx
    <- List.fold_left (fun cus cu -> CU.Set.add cu cus) t.quoted_cmx cus

let get_quoted_cmi t = t.quoted_cmi

let get_quoted_cmx t = t.quoted_cmx

(* Consistency check between interfaces and implementations: *)

(* An import with a CRC is preferred to an alias of the same name. *)
let add_import import imports =
  CU.Name.Map.update (Import_info.name import)
    (function
      | Some old when Option.is_some (Import_info.Intf.crc old) -> Some old
      | Some _ | None -> Some import)
    imports

(* The .cmi of an interface whose imports are left to be checked is loaded from
   its recorded location, or looked up in the load path under
   -ignore-persistent-deps. *)
let find_pending_cmi ~source name ~cmi_path =
  if !Clflags.ignore_persistent_deps
  then
    match Load_path.find_normalized (CU.Name.to_string name ^ ".cmi") with
    | filename -> filename
    | exception Not_found -> raise (Error (Pending_imports (source, name)))
  else
    match Load_path.resolve_manifest_location cmi_path with
    | Some filename when Sys.file_exists filename -> filename
    | Some _ | None -> raise (Error (Recorded_cmi_not_found (name, cmi_path)))

let rec check_interface t ~resolve ~source import =
  let name = Import_info.name import in
  CU.Name.Tbl.replace t.interfaces name ();
  Option.iter
    (fun crc -> Cmi_consistbl.check t.crc_interfaces name () crc source)
    (Import_info.Intf.crc import);
  match
    Compilation_unit_intf.Found.cmi_path (Import_info.Intf.found import)
  with
  | None -> None
  | Some cmi_path when not resolve ->
    CU.Name.Tbl.replace t.unresolved_pending_imports name cmi_path;
    None
  | Some cmi_path -> (
    match CU.Name.Tbl.find_opt t.resolved_pending_imports name with
    | Some _ as imports -> imports
    | None ->
      let source = find_pending_cmi ~source name ~cmi_path in
      let cmi = Cmi_format.read_cmi_lazy source in
      Cmi_consistbl.check t.crc_interfaces name () cmi.cmi_crc source;
      let self =
        Import_info.Intf.create_loaded
          (Compilation_unit_intf.Found.without_cmi_path name)
          ~crc:cmi.cmi_crc
      in
      let imports =
        Array.fold_left
          (fun imports import ->
            match check_interface t ~resolve ~source import with
            | None -> add_import import imports
            | Some resolved ->
              CU.Name.Map.fold (fun _ -> add_import) resolved imports)
          (CU.Name.Map.singleton name self)
          cmi.cmi_crcs
      in
      CU.Name.Tbl.replace t.resolved_pending_imports name imports;
      Some imports)

let check_interfaces t ~resolve ~source imports =
  let resolved = Array.map (check_interface t ~resolve ~source) imports in
  if Array.for_all Option.is_none resolved
  then imports
  else
    let add (names, by_name) import =
      let name = Import_info.name import in
      let names =
        if CU.Name.Map.mem name by_name then names else name :: names
      in
      names, add_import import by_name
    in
    let acc = ref ([], CU.Name.Map.empty) in
    Array.iteri
      (fun i import ->
        match resolved.(i) with
        | None -> acc := add !acc import
        | Some resolved ->
          acc
            := CU.Name.Map.fold
                 (fun _ import acc -> add acc import)
                 resolved !acc)
      imports;
    let names, by_name = !acc in
    List.rev_map (fun name -> CU.Name.Map.find name by_name) names
    |> Array.of_list

let check_cmi_consistency t ~resolve file_name cmis =
  try check_interfaces t ~resolve ~source:file_name cmis
  with
  | Cmi_consistbl.Inconsistency
      { unit_name = name; inconsistent_source = user; original_source = auth }
  ->
    raise (Error (Inconsistent_interface (name, user, auth)))

let check_cmx_consistency t file_name cmxs =
  try
    Array.iter
      (fun import ->
        let name = Import_info.cu import in
        let crco = Import_info.crc import in
        t.implementations <- CU.Set.add name t.implementations;
        match crco with
        | None ->
          if CU.Set.mem name t.cmx_required
          then raise (Error (Missing_cmx (file_name, name)))
        | Some crc ->
          Cmx_consistbl.check t.crc_implementations name () crc file_name)
      cmxs
  with
  | Cmx_consistbl.Inconsistency
      { unit_name = name; inconsistent_source = user; original_source = auth }
  ->
    raise (Error (Inconsistent_implementation (name, user, auth)))

let check_consistency t ~resolve ~unit cmis cmxs =
  let cmis = check_cmi_consistency t ~resolve unit.file_name cmis in
  check_cmx_consistency t unit.file_name cmxs;
  let ui_unit = CU.name unit.name in
  (try
     let source = CU.Tbl.find t.implementations_defined unit.name in
     raise (Error (Multiple_definition (ui_unit, unit.file_name, source)))
   with Not_found -> ());
  t.implementations <- CU.Set.add unit.name t.implementations;
  Cmx_consistbl.check t.crc_implementations unit.name () unit.crc unit.file_name;
  CU.Tbl.replace t.implementations_defined unit.name unit.file_name;
  if CU.is_packed unit.name
  then t.cmx_required <- CU.Set.add unit.name t.cmx_required;
  cmis

let extract_crc_interfaces t =
  CU.Name.Tbl.fold
    (fun name () crcs ->
      let import =
        match
          ( Cmi_consistbl.find t.crc_interfaces name,
            CU.Name.Tbl.find_opt t.unresolved_pending_imports name )
        with
        | Some ((), crc), Some cmi_path ->
          Import_info.Intf.create_loaded
            (Compilation_unit_intf.Found.create name ~cmi_path)
            ~crc
        | crc, _ -> Import_info.Intf.create name ~crc:(Option.map snd crc)
      in
      import :: crcs)
    t.interfaces []

let extract_crc_implementations t =
  Cmx_consistbl.fold_map t.implementations ~init:[]
    ~f:(fun acc cu crc ->
      let crc = Option.map (fun ((), crc) -> crc) crc in
      Import_info.create_normal cu ~crc :: acc)
    t.crc_implementations

(* Add C objects and options and "custom" info from a library descriptor. See
   bytecomp/bytelink.ml for comments on the order of C objects. *)

let add_ccobjs t origin (l : Cmx_format.library_infos) =
  if not !Clflags.no_auto_link
  then (
    t.lib_ccobjs <- l.lib_ccobjs @ t.lib_ccobjs;
    let replace_origin =
      Misc.replace_substring ~before:"$CAMLORIGIN" ~after:origin
    in
    t.lib_ccopts <- List.map replace_origin l.lib_ccopts @ t.lib_ccopts)

let is_required t name =
  try
    ignore (Hashtbl.find t.missing_globals name);
    true
  with Not_found -> false

let add_required t by import =
  let name = Import_info.cu import in
  try
    let rq = Hashtbl.find t.missing_globals name in
    rq := by :: !rq
  with Not_found -> Hashtbl.add t.missing_globals name (ref [by])

let remove_required t name = Hashtbl.remove t.missing_globals name

let extract_missing_globals t =
  let mg = ref [] in
  let fmt = function
    | file, None -> file
    | file, Some part -> Format_doc.asprintf "%s(%a)" file CU.Name.print part
  in
  Hashtbl.iter
    (fun md rq -> mg := (md, List.map fmt !rq) :: !mg)
    t.missing_globals;
  !mg

let assume_no_prefix modname =
  (* We're the linker, so we assume that everything's already been packed, so no
     module needs its prefix considered. *)
  CU.create CU.Prefix.empty modname

let make_globals_map t units_list =
  (* The order in which entries appear in the globals map does not matter (see
     the natdynlink code). *)
  let find_crc name =
    Cmi_consistbl.find t.crc_interfaces name
    |> Option.map (fun (_unit, crc) -> crc)
  in
  let interfaces = CU.Name.Tbl.copy t.interfaces in
  let defined =
    List.map
      (fun unit ->
        let name = CU.name unit.name in
        let intf_crc = find_crc name in
        CU.Name.Tbl.remove interfaces name;
        let syms = List.map Symbol.for_compilation_unit unit.defines in
        unit.name, intf_crc, Some unit.crc, syms)
      units_list
  in
  CU.Name.Tbl.fold
    (fun name () globals_map ->
      let intf_crc = find_crc name in
      (assume_no_prefix name, intf_crc, None, []) :: globals_map)
    interfaces defined

let lib_ccobjs t = t.lib_ccobjs

let lib_ccopts t = t.lib_ccopts

(* Error report *)

open Format_doc

let report_error ppf = function
  | File_not_found name ->
    fprintf ppf "Cannot find file %a" Location.Doc.quoted_filename name
  | Companion_object_file_not_found_via_manifest
      { object_filename; requested_filename } ->
    fprintf ppf
      "@[<hov>Cannot find file %a,@ the object file accompanying %a:@ the \
       latter was resolved through a manifest entry (see -I-manifest),@ so its \
       object file must be listed as a separate manifest entry@]"
      Location.Doc.quoted_filename object_filename Location.Doc.quoted_filename
      requested_filename
  | Not_an_object_file name ->
    fprintf ppf "The file %a is not a compilation unit description"
      Location.Doc.quoted_filename name
  | Missing_implementations l ->
    let print_references ppf = function
      | [] -> ()
      | r1 :: rl ->
        fprintf ppf "%s" r1;
        List.iter (fun r -> fprintf ppf ",@ %s" r) rl
    in
    let print_modules ppf =
      List.iter (fun (md, rq) ->
          fprintf ppf "@ @[<hov 2>%a referenced from %a@]"
            CU.print_as_inline_code md print_references rq)
    in
    fprintf ppf
      "@[<v 2>No implementations provided for the following modules:%a@]"
      print_modules l
  | Inconsistent_interface (intf, file1, file2) ->
    fprintf ppf
      "@[<hov>Files %a@ and %a@ make inconsistent assumptions over interface \
       %a@]"
      Location.Doc.quoted_filename file1 Location.Doc.quoted_filename file2
      CU.Name.print_as_inline_code intf
  | Pending_imports (file, intf) ->
    fprintf ppf
      "@[<hov>%a@ leaves the imports of interface %a@ to be checked,@ but its \
       compiled interface@ cannot be found in the load path,@ and %a@ forbids \
       loading it@ from its recorded location@]"
      Location.Doc.quoted_filename file CU.Name.print_as_inline_code intf
      Misc.Style.inline_code "-ignore-persistent-deps"
  | Recorded_cmi_not_found (intf, cmi_path) ->
    fprintf ppf
      "@[<hov>The compiled interface for %a@ was recorded at %a@ relative to \
       the manifest files root,@ where it cannot be found@]"
      CU.Name.print_as_inline_code intf Location.Doc.quoted_filename cmi_path
  | Persistent_deps_when_linking ->
    fprintf ppf
      "@[<hov>%a@ cannot be used when linking an executable,@ which has no \
       place to record where its dependencies are@]"
      Misc.Style.inline_code "-persistent-deps"
  | Inconsistent_implementation (intf, file1, file2) ->
    fprintf ppf
      "@[<hov>Files %a@ and %a@ make inconsistent assumptions over \
       implementation %a@]"
      Location.Doc.quoted_filename file1 Location.Doc.quoted_filename file2
      CU.print_as_inline_code intf
  | Multiple_definition (modname, file1, file2) ->
    fprintf ppf "@[<hov>Files %a@ and %a@ both define a module named %a@]"
      Location.Doc.quoted_filename file1 Location.Doc.quoted_filename file2
      CU.Name.print_as_inline_code modname
  | Missing_cmx (filename, name) ->
    fprintf ppf
      "@[<hov>File %a@ was compiled without access@ to the .cmx file@ for \
       module %a,@ which was produced by `ocamlopt -for-pack'.@ Please \
       recompile %a@ with the correct `-I' option@ so that %a.cmx@ is found.@]"
      Location.Doc.quoted_filename filename CU.print_as_inline_code name
      Location.Doc.quoted_filename filename CU.print_as_inline_code name
  | Linking_error exitcode ->
    fprintf ppf "Error during linking (exit code %d)" exitcode
  | Archiver_error name ->
    fprintf ppf "Error while creating the library %s" name
  | Metaprogramming_not_supported_by_backend filename ->
    fprintf ppf
      "@[<hov>The file %a@ can only be compiled with a backend with support \
       for metaprogramming@]"
      Location.Doc.quoted_filename filename
  | Requires_metaprogramming_without_flag filename ->
    fprintf ppf
      "@[<hov>The library %a@ requires metaprogramming support@ but \
       -uses-metaprogramming was not passed@]"
      Location.Doc.quoted_filename filename

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer_file report_error err)
    | _ -> None)
