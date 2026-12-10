(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*   Xavier Leroy, projet Gallium, INRIA Rocquencourt                     *)
(*   Gabriel Scherer, projet Parsifal, INRIA Saclay                       *)
(*                                                                        *)
(*   Copyright 2019 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Persistent structure descriptions *)

open Misc
open Cmi_format

module CU = Compilation_unit
module Consistbl = Consistbl.Make (CU.Name.Found) (Unit)
module Style = Misc.Style

let add_delayed_check_forward = ref (fun _ -> assert false)

type error =
  | Illegal_renaming of CU.Name.t * CU.Name.t * filepath
  | Inconsistent_import of CU.Name.t * filepath * filepath
  | Need_recursive_types of CU.Name.t
  | Direct_reference_from_wrong_package of
      CU.t * filepath * CU.Prefix.t
  | Illegal_import_of_parameter of Global_module.Name.t * filepath
  | Not_compiled_as_parameter of Global_module.Name.t
  | Imported_module_has_unset_parameter of
      { imported : Global_module.Name.t;
        parameter : Global_module.Parameter_name.t;
      }
  | Imported_module_has_no_such_parameter of
      { imported : CU.Name.t;
        valid_parameters : Global_module.Parameter_name.t list;
        parameter : Global_module.Parameter_name.t;
        value : Global_module.Name.t;
      }
  | Not_compiled_as_argument of
      { param : Global_module.Parameter_name.t;
        value : Global_module.Name.t;
        filename : filepath;
      }
  | Argument_type_mismatch of
      { value : Global_module.Name.t;
        filename : filepath;
        expected : Global_module.Parameter_name.t;
        actual : Global_module.Parameter_name.t;
      }
  | Unbound_module_as_argument_value of
      { instance: Global_module.Name.t;
        value: Global_module.Name.t;
      }
  | Recorded_cmi_unavailable of
      { intf : CU.Name.t;
        cmi_path : filepath;
        filename : filepath option;
      }
  | Pending_imports of
      { intf : CU.Name.t;
        cmi_path : filepath;
      }

(* These errors are location-less and will be logged and re-raised in Env *)
exception Error of error
let error err = raise (Error err)

module Persistent_signature = struct
  type t =
    { filename : string;
      cmi : Cmi_format.cmi_infos_lazy;
      include_flags : Load_path.include_flags;
      manifest_location : string option }

  let load = ref (fun ~allow_hidden ~unit_name ->
<<<<<<< Merlin:pending-cmi-imports-standalone
    let unit_name = CU.Name.to_string unit_name in
    match
      Load_path.find_normalized_with_include_flags (unit_name ^ ".cmi")
    with
    | filename, include_flags when allow_hidden ->
      let cmi = Cmi_cache.read filename in
      Some { filename; cmi; include_flags }
    | filename, ({ visibility = Visible; _ } as include_flags) ->
      let cmi = Cmi_cache.read filename in
      Some { filename; cmi; include_flags }
    | _, { visibility = Hidden; _ }
    | exception Not_found -> None)
||||||| Compiler:last-imported
    let unit_name = CU.Name.to_string unit_name in
    match
      Load_path.find_normalized_with_include_flags (unit_name ^ ".cmi")
    with
    | filename, include_flags when allow_hidden ->
      Some { filename; cmi = read_cmi_lazy filename; include_flags }
    | filename, ({ visibility = Visible; _ } as include_flags) ->
      Some { filename; cmi = read_cmi_lazy filename; include_flags }
    | _, { visibility = Hidden; _ }
    | exception Not_found -> None)
=======
    let intf = CU.Name.Found.intf unit_name in
    let cmi_path =
      if !Clflags.use_persistent_deps then CU.Name.Found.cmi_path unit_name
      else None
    in
    match cmi_path with
    | Some cmi_path ->
      (* A recorded location is authoritative: the cmi is loaded from there
         without consulting the load path, and failing that is an error
         rather than a reason to search the load path. Its visibility is not
         checked either. *)
      let filename = Load_path.resolve_manifest_location cmi_path in
      begin match filename with
      | Some filename when Sys.file_exists filename ->
        Some { filename; cmi = read_cmi_lazy filename;
               include_flags =
                 { visibility = Visible; cmx_guaranteed = false };
               manifest_location = Some cmi_path }
      | Some _ | None ->
        error (Recorded_cmi_unavailable { intf; cmi_path; filename })
      end
    | None ->
      let unit_name = CU.Name.to_string intf in
      match
        Load_path.find_normalized_with_origin (unit_name ^ ".cmi")
      with
      | { path = filename; include_flags; manifest_location }
        when allow_hidden ->
        Some { filename; cmi = read_cmi_lazy filename; include_flags;
               manifest_location }
      | { path = filename;
          include_flags = { visibility = Visible; _ } as include_flags;
          manifest_location } ->
        Some { filename; cmi = read_cmi_lazy filename; include_flags;
               manifest_location }
      | { include_flags = { visibility = Hidden; _ }; _ }
      | exception Not_found -> None)
>>>>>>> Compiler:HEAD
end

type can_load_cmis =
  | Can_load_cmis
  | Cannot_load_cmis of Lazy_backtrack.log

(* Whether a global name was first encountered in this module or by importing
   from somewhere else *)
type global_name_mentioned_by =
  | Current
  | Other of Global_module.Name.t

type global_name_info = {
  gn_global : Global_module.With_precision.t;
  gn_mentioned_by : global_name_mentioned_by; (* For error reporting *)
}

(* Data relating directly to a .cmi - does not depend on arguments *)
type import = {
  imp_is_param : bool;
  imp_params : Global_module.Parameter_name.t list;
  imp_arg_signature : Types.arg_signature option;
  imp_impl : CU.t option; (* None iff import is a parameter *)
  imp_raw_sign : Signature_with_global_bindings.t;
  imp_filename : string;
  (* Where the cmi is, relative to the manifest files root, when it was found
     through a manifest or a recorded location (see [CU.Name.Found]); empty
     otherwise. *)
  imp_manifest_location : filepath;
  imp_uid : Shape.Uid.t;
  imp_include_flags: Load_path.include_flags;
  imp_crc : Digest.t;
  imp_crcs : Import_info.Intf.t array;
  imp_flags : Cmi_format.pers_flags list;
  imp_cmi_name : CU.Name.t;
  (* Physically the [cmi_name] of the [cmi_infos] this import was read from;
     Merlin compares it with [==] against the [Cmi_cache] entry. *)
}

<<<<<<< Merlin:pending-cmi-imports-standalone
(* If a .cmi file is missing (or failed to load), we store it as Missing in the
   cache. We use Invalid when a .cmi is present, readable, but is inconsistent.
   *)
||||||| Compiler:last-imported
(* If a .cmi file is missing (or invalid), we
   store it as Missing in the cache. *)
=======
(* The location to record for [imp], empty if none: recording is enabled by
   -persistent-deps, and only cmis found through manifests have a location. *)
let cmi_path_to_record imp =
  if !Clflags.persistent_deps then imp.imp_manifest_location else ""

(* If a .cmi file is missing (or invalid), we
   store it as Missing in the cache. *)
>>>>>>> Compiler:HEAD
type import_info =
  | Missing of { hidden_were_allowed : bool }
  | Found of import
  | Invalid of import

(* Data relating to a global name (possibly with arguments) but not necessarily
   a value in scope. For example, if we've encountered a module only by seeing
   it used as the name or value of an argument in a [Global_module.Name.t], we
   won't bind it or construct a [pers_struct] for it but it will have a
   [pers_name]. *)
type pers_name = {
  pn_import : import;
  pn_global : Global_module.t;
  pn_sign : Subst.Lazy.persistent_signature;
}

(* What a global identifier is actually bound to in Lambda code *)
type binding =
  | Runtime_parameter of Ident.t (* Bound to a runtime parameter *)
  | Constant of Compilation_unit.t (* Bound to a static constant *)

(* Data relating to an actual referenceable module, with a signature and a
   representation in memory. *)
type 'a pers_struct_info = {
  ps_name_info: pers_name;
  ps_binding: binding;
  ps_canonical : bool;
  ps_val : 'a;
}

module Param_set = Global_module.Parameter_name.Set

(* If you add something here, _do not forget_ to add it to [clear]! *)
type 'a t = {
  globals : (Global_module.Name.t, global_name_info) Hashtbl.t;
  imports : (CU.Name.t, import_info) Hashtbl.t;
  persistent_names : (Global_module.Name.t, pers_name) Hashtbl.t;
  persistent_structures :
    (Global_module.Name.t, 'a pers_struct_info) Hashtbl.t;
  locals_bound_to_runtime_parameters : unit Ident.Tbl.t;
  imported_units: CU.Name.Set.t ref;
  imported_opaque_units: CU.Name.Set.t ref;
  quoted_intfs: CU.Name.Set.t ref;
  quoted_impls: CU.Set.t ref;
  param_imports : Param_set.t ref;
  (* An interface recorded with a location has its imports left pending (see
     [Import_info.Intf.create_loaded]). *)
  crc_units: Consistbl.t;
  can_load_cmis: can_load_cmis ref;
  short_paths_basis: Short_paths.Basis.t ref;
}

let empty () = {
  globals = Hashtbl.create 17;
  imports = Hashtbl.create 17;
  persistent_names = Hashtbl.create 17;
  persistent_structures = Hashtbl.create 17;
  locals_bound_to_runtime_parameters = Ident.Tbl.create 17;
  imported_units = ref CU.Name.Set.empty;
  imported_opaque_units = ref CU.Name.Set.empty;
  quoted_intfs = ref CU.Name.Set.empty;
  quoted_impls = ref CU.Set.empty;
  param_imports = ref Param_set.empty;
  crc_units = Consistbl.create ();
  can_load_cmis = ref Can_load_cmis;
  short_paths_basis = ref (Short_paths.Basis.create ());
}

let clear penv =
  let {
    globals;
    imports;
    persistent_names;
    persistent_structures;
    locals_bound_to_runtime_parameters;
    imported_units;
    imported_opaque_units;
    quoted_intfs;
    quoted_impls;
    param_imports;
    crc_units;
    can_load_cmis;
    short_paths_basis;
  } = penv in
  Hashtbl.clear globals;
  Hashtbl.clear imports;
  Hashtbl.clear persistent_names;
  Hashtbl.clear persistent_structures;
  Ident.Tbl.clear locals_bound_to_runtime_parameters;
  imported_units := CU.Name.Set.empty;
  imported_opaque_units := CU.Name.Set.empty;
  quoted_intfs := CU.Name.Set.empty;
  quoted_impls := CU.Set.empty;
  param_imports := Param_set.empty;
  Consistbl.clear crc_units;
  can_load_cmis := Can_load_cmis;
  short_paths_basis := Short_paths.Basis.create ();
  ()

let clear_missing {imports; _} =
  let missing_entries =
    Hashtbl.fold
      (fun name r acc -> match r with
       | Missing _ -> name :: acc
       | Found _ | Invalid _ -> acc)
      imports []
  in
  List.iter (Hashtbl.remove imports) missing_entries

let add_import {imported_units; _} s =
  imported_units := CU.Name.Set.add s !imported_units

let rec add_imports_in_name penv (g : Global_module.Name.t) =
  add_import penv (g |> CU.Name.of_head_of_global_name);
  let add_in_arg ({ param; value } : Global_module.Name.argument) =
    add_import penv (param |> CU.Name.of_parameter_name);
    add_imports_in_name penv value
  in
  List.iter add_in_arg g.args

let register_import_as_opaque {imported_opaque_units; _} s =
  imported_opaque_units := CU.Name.Set.add s !imported_opaque_units

let find_import_info_in_cache {imports; _} import =
  match Hashtbl.find imports import with
  | exception Not_found -> None
  | Missing _ | Invalid _ -> None
  | Found imp -> Some imp

let find_info_in_cache {persistent_structures; _} name =
  match Hashtbl.find persistent_structures name with
  | exception Not_found -> None
  | ps -> Some ps

let find_in_cache penv name =
  find_info_in_cache penv name |> Option.map (fun ps -> ps.ps_val)

let register_parameter ({param_imports; _} as penv) modname =
  let import = CU.Name.of_parameter_name modname in
  begin match find_import_info_in_cache penv import with
  | None ->
      (* Not loaded yet; if it's wrong, we'll get an error at load time *)
      ()
  | Some imp ->
      if not imp.imp_is_param then
        error (Not_compiled_as_parameter
                 (Global_module.Name.of_parameter_name modname))
  end;
  param_imports := Param_set.add modname !param_imports

(* A recorded location is passed on without loading the .cmi. If the interface
   is already known without one, its imports have been checked already. *)
let import_crc penv ~source found crc =
  let {crc_units; _} = penv in
  match Consistbl.find crc_units found with
  | Some ((), known_crc) when Digest.equal known_crc crc -> ()
  | _ ->
    add_import penv (CU.Name.Found.intf found);
    Consistbl.check crc_units found () crc source

let import_crcs penv ~source crcs =
  Array.iter
    (fun import_info ->
       Option.iter
         (import_crc penv ~source (Import_info.Intf.found import_info))
         (Import_info.Intf.crc import_info))
    crcs

(* An interface with a location to record is checked by its crc only, and its
   imports are left pending; otherwise its imports are checked too. *)
let check_consistency penv modname imp =
  let source = imp.imp_filename in
  try
    let cmi_path = cmi_path_to_record imp in
    let found = CU.Name.Found.create modname ~cmi_path in
    import_crc penv ~source found imp.imp_crc;
    if String.equal cmi_path "" then import_crcs penv ~source imp.imp_crcs
  with Consistbl.Inconsistency {
      unit_name = name;
      inconsistent_source = source;
      original_source = auth;
    } ->
    error (Inconsistent_import(CU.Name.Found.intf name, auth, source))

let is_registered_parameter_import {param_imports; _} name =
  Global_module.Name.mem_parameter_set name !param_imports

let is_parameter_import t modname =
  let import = CU.Name.of_head_of_global_name modname in
  match find_import_info_in_cache t import with
  | Some { imp_is_param; _ } -> imp_is_param
  | None -> is_registered_parameter_import t modname

let can_load_cmis penv =
  !(penv.can_load_cmis)
let set_can_load_cmis penv setting =
  penv.can_load_cmis := setting
let short_paths_basis penv =
  !(penv.short_paths_basis)

let without_cmis penv f x =
  let log = Lazy_backtrack.log () in
  let res =
    Misc.(protect_refs
            [R (penv.can_load_cmis, Cannot_load_cmis log)]
            (fun () -> f x))
  in
  Lazy_backtrack.backtrack log;
  res

let fold {persistent_structures; _} f x =
  Hashtbl.fold
    (fun name ps x -> if ps.ps_canonical then f name ps.ps_val x else x)
    persistent_structures x

let register_pers_for_short_paths penv modname ps components =
  let old_style_crcs =
    ps.ps_name_info.pn_import.imp_crcs
    |> Array.to_list
    |> List.map
         (fun import ->
            let name = Import_info.name import in
            let crc = Import_info.crc import in
            name, crc)
  in
  let depends, alias_depends =
    List.fold_left
      (fun (deps, alias_deps) (name, digest) ->
         let name_as_string = Compilation_unit.Name.to_string name in
         Short_paths.Basis.add (short_paths_basis penv) name_as_string;
         match digest with
         | None -> deps, name_as_string :: alias_deps
         | Some _ -> name_as_string :: deps, alias_deps)
      ([], []) old_style_crcs
  in
  let desc =
    Short_paths.Desc.Module.(Fresh (Signature components))
  in
  let is_deprecated =
    List.exists
      (function
        | Alerts alerts ->
          Misc.Stdlib.String.Map.mem "deprecated" alerts ||
          Misc.Stdlib.String.Map.mem "ocaml.deprecated" alerts
        | _ -> false)
      ps.ps_name_info.pn_import.imp_flags
  in
  let deprecated =
    if is_deprecated then Short_paths.Desc.Deprecated
    else Short_paths.Desc.Not_deprecated
  in
  (* CR parameterized modules: [depends] and [alias_depends] are missing instantiation. *)
  Short_paths.Basis.load (short_paths_basis penv) modname
    ~depends ~alias_depends desc ps.ps_name_info.pn_import.imp_include_flags.visibility
    deprecated
(* Reading persistent structures from .cmi files *)

let save_import penv crc modname flags filename =
  let {crc_units; _} = penv in
  List.iter
    (function
        | Rectypes -> ()
        | Alerts _ -> ()
        | Opaque -> register_import_as_opaque penv modname)
    flags;
  Consistbl.check crc_units (CU.Name.Found.without_cmi_path modname) () crc
    filename;
  add_import penv modname

(* Add an import to the hash table. Checks that we are allowed to access
   this .cmi. *)

let acknowledge_import penv ~check modname pers_sig =
  let { Persistent_signature.filename; cmi; include_flags; manifest_location }
    = pers_sig
  in
  let found_name = cmi.cmi_name in
  let kind = cmi.cmi_kind in
  let params = cmi.cmi_params in
  let crc = cmi.cmi_crc in
  let crcs = cmi.cmi_crcs in
  let flags = cmi.cmi_flags in
  let sign = Signature_with_global_bindings.read_from_cmi cmi in
  let is_param =
    match kind with
    | Normal _ -> false
    | Parameter -> true
  in
  let arg_signature, impl =
    match kind with
    | Normal { cmi_arg_signature; cmi_impl } ->
        cmi_arg_signature, Some cmi_impl
    | Parameter -> None, None
  in
  let uid =
    (* Awkwardly, we need to make sure the uid includes the pack prefix, which
       is only stored in the [cmi_impl], which only exists for the kind
       [Normal]. (There can be no pack prefix for a parameter, so it's not like
       we're missing information, but it is awkward.) *)
    (* CR-someday lmaurer: Just store the pack prefix separately like we used
       to. Then we wouldn't need [cmi_impl] at all. *)
    match kind with
    | Normal { cmi_impl; _ } -> Shape.Uid.of_compilation_unit_id cmi_impl
    | Parameter -> Shape.Uid.of_compilation_unit_name modname
  in
  let {imports; _} = penv in
  let import =
    { imp_is_param = is_param;
      imp_params = params;
      imp_arg_signature = arg_signature;
      imp_impl = impl;
      imp_raw_sign = sign;
      imp_filename = filename;
      imp_manifest_location = Option.value manifest_location ~default:"";
      imp_uid = uid;
      imp_include_flags = include_flags;
      imp_crc = crc;
      imp_crcs = crcs;
      imp_flags = flags;
      imp_cmi_name = found_name;
    }
  in
<<<<<<< Merlin:pending-cmi-imports-standalone
  begin try
  if not (CU.Name.equal modname found_name) then
    error (Illegal_renaming(modname, found_name, filename));
  List.iter
    (function
        | Rectypes ->
            if not !Clflags.recursive_types then
              error (Need_recursive_types(modname))
        | Alerts _ -> ()
        | Opaque -> register_import_as_opaque penv modname)
    flags;
  begin match kind, Current_unit.get_cu () with
  | Normal { cmi_impl = imported_unit }, Some current_unit ->
      let access_allowed =
        CU.can_access_by_name imported_unit ~accessed_by:current_unit
      in
      if not access_allowed then
        let prefix = CU.for_pack_prefix current_unit in
        error (Direct_reference_from_wrong_package (imported_unit, filename, prefix));
  | _, _ -> ()
  end;
  if check then check_consistency penv import
  with Error _ as exn ->
    (* Merlin needs to know that a module was found even if it is invalid to
       properly invalidate the cache. *)
    Hashtbl.replace imports modname (Invalid import);
    raise exn
  end;
||||||| Compiler:last-imported
  if check then check_consistency penv import;
=======
  if check then check_consistency penv modname import;
>>>>>>> Compiler:HEAD
  Hashtbl.add imports modname (Found import);
  import

let read_import penv ~check modname cmi =
  let filename = Unit_info.Artifact.filename cmi in
  add_import penv modname;
  let cmi = Cmi_cache.read filename in
  let pers_sig =
    { Persistent_signature.filename; cmi;
      include_flags =
        { visibility = Visible; cmx_guaranteed = false };
      manifest_location = None }
  in
  acknowledge_import penv ~check modname pers_sig

let check_visibility ~allow_hidden imp =
  match imp.imp_include_flags.visibility with
  | Hidden when not allow_hidden -> raise Not_found
  | Hidden | Visible -> ()

let find_import ~allow_hidden penv ~check modname =
  let {imports; _} = penv in
  let intf = CU.Name.Found.intf modname in
  if CU.Name.equal intf CU.Name.predef_exn then raise Not_found;
  match Hashtbl.find imports intf with
  | Found imp -> check_visibility ~allow_hidden imp; imp
  | Missing { hidden_were_allowed = true } -> raise Not_found
  | Missing { hidden_were_allowed = false }
  | Invalid _ | exception Not_found ->
      match can_load_cmis penv with
      | Cannot_load_cmis _ -> raise Not_found
      | Can_load_cmis ->
          let psig =
            match !Persistent_signature.load ~allow_hidden ~unit_name:modname with
            | Some psig -> psig
            | None ->
<<<<<<< Merlin:pending-cmi-imports-standalone
                Hashtbl.replace imports modname
                  (Missing { hidden_were_allowed = allow_hidden });
||||||| Compiler:last-imported
                if allow_hidden then Hashtbl.add imports modname Missing;
=======
                if allow_hidden then Hashtbl.add imports intf Missing;
>>>>>>> Compiler:HEAD
                raise Not_found
          in
          add_import penv intf;
          acknowledge_import penv ~check intf psig

let remember_global { globals; _ } global ~precision ~mentioned_by =
  let global_name = Global_module.to_name global in
  match Hashtbl.find globals global_name with
  | exception Not_found ->
      Hashtbl.add globals global_name
        { gn_global = (global, precision);
          gn_mentioned_by = mentioned_by;
        }
  | { gn_global = old_global;
      gn_mentioned_by = first_mentioned_by } ->
      let new_global = global, precision in
      match
        Global_module.With_precision.meet old_global new_global
      with
      | updated_global ->
          if not (old_global == updated_global) then
            Hashtbl.replace globals global_name
              { gn_global = updated_global;
                gn_mentioned_by = first_mentioned_by }
      | exception Global_module.With_precision.Inconsistent ->
          let pp_mentioned_by ppf = function
            | Current ->
                Format_doc.fprintf ppf "this compilation unit"
            | Other modname ->
                Style.as_inline_code Global_module.Name.print ppf modname
          in
          Misc.fatal_errorf_doc
            "@[<hov>The name %a@ was bound to %a@ by %a@ \
             but it is instead bound to %a@ by %a.@]"
            (Style.as_inline_code Global_module.Name.print) global_name
            (Style.as_inline_code Global_module.With_precision.print) old_global
            pp_mentioned_by first_mentioned_by
            (Style.as_inline_code Global_module.With_precision.print) new_global
            pp_mentioned_by mentioned_by

let rec approximate_global_by_name penv global_name =
  let { param_imports; _ } = penv in
  (* We're not looking up this global's .cmi, so we can't know its parameters
     exactly. Therefore we don't know what the hidden arguments in the
     elaborated [Global_module.t] should be. However, we know that each hidden
     argument is (a) not a visible argument and (b) a parameter of the importing
     module (subset rule). Therefore it is a sound overapproximation to take as
     a hidden argument each known parameter that isn't the name of a visible
     argument. *)
  let ({ head; args = visible_args } : Global_module.Name.t) = global_name in
  let params_not_being_passed, visible_args =
    List.fold_left_map
      (fun params ({ param; value } : _ Global_module.Argument.t) ->
         let params = Param_set.remove param params in
         let value = approximate_global_by_name penv value in
         let arg : _ Global_module.Argument.t = { param; value } in
         params, arg)
      !param_imports
      visible_args
  in
  let hidden_args =
    Param_set.elements params_not_being_passed
  in
  let global = Global_module.create_exn head visible_args ~hidden_args in
  remember_global penv global ~precision:Approximate ~mentioned_by:Current;
  global

let current_unit_is_aux name ~allow_args =
  match Current_unit.get_cu () with
  | None -> false
  | Some current ->
      match CU.to_global_name current with
      | Some { head; args } ->
          (args = [] || allow_args)
          && CU.Name.equal name (head |> CU.Name.of_string)
      | None -> false

let current_unit_is name =
  current_unit_is_aux name ~allow_args:false

let current_unit_is_instance_of name =
  current_unit_is_aux name ~allow_args:true

(* Enforce the subset rule: we can only refer to a module if that module's
   parameters are also our parameters. This assumes that all of the arguments in
   [global] have already been checked, so we only need to check [global]
   itself (in other words, we don't need to recurse).

   Formally, the subset rule for an unelaborated global (that is, a
   [Global_module.Name.t]) says that [M[P_1:A_1]...[P_n:A_n]] is accessible if,
   for each parameter [P] that [M] takes, either [P] is one of the parameters
   [P_i], or the current compilation unit also takes [P].

   This function takes an _elaborated_ global (that is, a [Global_module.t]),
   which "bakes in" crucial information: all of the instantiated module's
   parameters are accounted for, so we need only concern ourselves with the
   syntax of the global and the current compilation unit's parameters.
   Specifically, the subset rule for an elaborated global says that
   [M[P_1:A_1]...[P_n:A_n]{Q_1:B_1}...{Q_m:B_m}] is accessible if each hidden
   argument value [B_i] is a parameter of the current unit. Operationally, this
   makes sense since the hidden argument [{Q:B}] means "as the argument [Q] to
   [M], we're passing our own parameter [B] along." (Currently [B] is always
   simply [Q] again. This is likely to change with future extensions, but the
   requirement will be the same: [B] needs to be something we're taking as a
   parameter.) *)
let check_for_unset_parameters penv global =
  List.iter
    (fun ({ param = parameter; value = arg_value } : Global_module.argument) ->
       let value_name = Global_module.to_name arg_value in
       if not (is_registered_parameter_import penv value_name) then
         error (Imported_module_has_unset_parameter {
             imported = Global_module.to_name global;
             parameter;
           }))
    global.Global_module.hidden_args

let mode_pers_mod staticity =
  let hint : _ Mode.Hint.const = Legacy Compilation_unit in
  Mode.With_regionality.of_const
    { Mode.With_regionality.Const.legacy with staticity }
    ~hint_monadic:hint ~hint_comonadic:hint

let rec global_of_global_name penv ~check name ~allow_excess_args =
  let load () =
    let pn =
      find_pers_name ~allow_hidden:true penv ~check name ~allow_excess_args
    in
    pn.pn_global
  in
  match Hashtbl.find penv.globals name with
  | { gn_global = (global, Exact); _ } -> global
  | { gn_global = (_, Approximate); _ } -> load ()
  | exception Not_found -> load ()

and compute_global penv modname ~params ~check ~allow_excess_args =
  let args =
    if allow_excess_args then
      (* Drop anything we already know is an excess argument, since otherwise
         we'll resolve it now only to throw it away in Global.subst. *)
      List.filter
        (fun ({ param; _ } : Global_module.Name.argument) ->
           List.exists (Global_module.Parameter_name.equal param) params)
        modname.Global_module.Name.args
    else modname.Global_module.Name.args
  in
  let arg_global_by_param_name =
    List.map
      (fun ({ param = name; value } : Global_module.Name.argument) ->
         match global_of_global_name penv ~check value ~allow_excess_args with
         | value -> name, value
         | exception Not_found ->
             error
               (Unbound_module_as_argument_value { instance = modname; value }))
      args
  in
  let subst : Global_module.subst =
    Global_module.Parameter_name.Map.of_list arg_global_by_param_name
  in
  if check && args <> [] then begin
    let compare_by_param param1 (param2, _) =
      Global_module.Parameter_name.compare param1 param2
    in
    Misc.Stdlib.List.merge_iter
      ~cmp:compare_by_param
      params
      arg_global_by_param_name
      ~left_only:
        (fun _ ->
           (* Parameter with no argument: fine (subset rule will be checked by
              [check_for_unset_parameters] later) *)
           ())
      ~right_only:
        (fun (param, value) ->
            (* Argument with no parameter: fine only if allowed by flag *)
            if not allow_excess_args then
              error (Imported_module_has_no_such_parameter {
                  imported = CU.Name.of_head_of_global_name modname;
                  valid_parameters = params;
                  parameter = param;
                  value = value |> Global_module.to_name;
                }))
      ~both:
        (fun expected_type (_arg_name, arg_value_global) ->
            let arg_value = arg_value_global |> Global_module.to_name in
            let pn =
              find_pers_name ~allow_hidden:true penv ~check arg_value
                ~allow_excess_args
            in
            let actual_type =
              match pn.pn_import.imp_arg_signature with
              | None ->
                  error (Not_compiled_as_argument
                           { param = expected_type; value = arg_value;
                             filename = pn.pn_import.imp_filename })
              | Some { Types.arg_param; _ } -> arg_param
            in
            if not (Global_module.Parameter_name.equal expected_type actual_type)
            then begin
              error (Argument_type_mismatch {
                  value = arg_value;
                  filename = pn.pn_import.imp_filename;
                  expected = expected_type;
                  actual = actual_type;
                })
            end)
  end;
  (* Form the name without any arguments at all, then substitute in all the
     arguments. A bit roundabout but should be sound *)
  let global_without_args =
    (* Won't raise an exception, since the hidden args are all different
       (since the params are different, or else we have bigger problems) *)
    Global_module.create_exn modname.Global_module.Name.head [] ~hidden_args:params
  in
  let global, _changed = Global_module.subst global_without_args subst in
  global

and acknowledge_pers_name penv check global_name import ~allow_excess_args =
  let {persistent_names; _} = penv in
  let params = import.imp_params in
  let global =
    compute_global penv global_name ~params ~check ~allow_excess_args
  in
  (* Check whether this global is already known. Possible if there are excess
     arguments (or there were in a previous call) since then more than one
     [global_name] will map to the same [global]. *)
  let canonical_global_name =
    (* The minimal form of the global name, without any excess arguments *)
    Global_module.to_name global
  in
  let pn =
    match Hashtbl.find_opt persistent_names canonical_global_name with
    | Some pn ->
        pn
    | None ->
        acknowledge_new_pers_name penv check canonical_global_name global import
  in
  if not (Global_module.Name.equal global_name canonical_global_name) then
    (* Just remember that both names point here. Note that we don't call
       [remember_global], since it will already have been called by
       [acknowledge_new_pers_name] (either just now or earlier). This is
       annoying in the case that there were _visible_ excess arguments, since
       the approximation will just stay in [penv.globals], but it doesn't do
       any damage and at some point it will be substituted away. *)
    (* CR-someday lmaurer: Modify [remember_global] so that it can remember
       multiple global names mapped to the same global. Only likely to be
       relevant if there are _a lot_ of bound globals. *)
    Hashtbl.add persistent_names global_name pn;
  pn
and acknowledge_new_pers_name penv check global_name global import =
  (* This checks only [global] itself without recursing into argument values.
     That's fine, however, since those argument values will have come from
     recursive calls to [global_of_global_name] and therefore have passed
     through here already. *)
  check_for_unset_parameters penv global;
  let {persistent_names; _} = penv in
  let sign = import.imp_raw_sign in
  let sign =
    let bindings =
      List.map
        (fun ({ param; value } : Global_module.argument) -> param, value)
        global.Global_module.visible_args
    in
    (* Only need to substitute the visible args, since the hidden args only
       reflect substitutions already made by visible args *)
    Signature_with_global_bindings.subst sign bindings
  in
  Array.iter
    (fun (bound_global, precision) ->
       remember_global penv bound_global ~precision
         ~mentioned_by:(Other global_name))
    sign.bound_globals;
  let pn_sign =
    let signature, staticity = sign.sign in
    let mode = Mode.With_regionality.disallow_right (mode_pers_mod staticity) in
    signature, mode
  in
  let pn = { pn_import = import;
             pn_global = global;
             pn_sign;
           } in
  if check then
    check_consistency penv (CU.Name.of_head_of_global_name global_name) import;
  Hashtbl.add persistent_names global_name pn;
  remember_global penv global ~precision:Exact ~mentioned_by:Current;
  pn

and find_pers_name ~allow_hidden penv ~check name ~allow_excess_args =
  let {persistent_names; _} = penv in
  match Hashtbl.find persistent_names name with
  | pn -> pn
  | exception Not_found ->
      let unit_name = CU.Name.of_head_of_global_name name in
      let import =
        find_import ~allow_hidden penv ~check
          (CU.Name.Found.without_cmi_path unit_name)
      in
      acknowledge_pers_name penv check name import ~allow_excess_args

let read_pers_name penv check intf filename =
  let import = read_import penv ~check intf filename in
  acknowledge_pers_name penv check (CU.Name.to_global_name intf) import

let normalize_global_name penv modname =
  let new_modname =
    global_of_global_name penv modname ~check:true ~allow_excess_args:true
    |> Global_module.to_name
  in
  if Global_module.Name.equal modname new_modname then modname else new_modname

let need_local_ident penv (global : Global_module.t) =
  (* There are three equivalent ways to phrase the question we're asking here:

     1. Is this either a parameter or an open import?
     2. Will the generated lambda code need a parameter to take this module's
          value?
     3. Is the value not statically bound?

     Crucially, all modules (besides the one being compiled or instantiated)
     must be either statically bound or toplevel parameters, since the actual
     functor calls that instantiate open modules happen elsewhere (so that they
     can happen exactly once). *)
  let global_name = global |> Global_module.to_name in
  let name = global_name |> CU.Name.of_head_of_global_name in
  if is_registered_parameter_import penv global_name
  then
    (* Already a parameter *)
    true
  else if current_unit_is name
  then
    (* Not actually importing it in the sense of needing its value (we're
       building its value!) *)
    false
  else if current_unit_is_instance_of name
  then
    (* We're instantiating the module, so (here and only here!) we're accessing
       its actual functor, which is a compile-time constant *)
    (* CR lmaurer: Relying on [current_unit_is_instance_of] here feels hacky
       when only a pretty specific call sequence gets here. *)
    false
  else if Global_module.is_complete global
  then
    (* It's a compile-time constant *)
    false
  else
    (* Some argument is missing, or some argument's argument is missing, etc.,
       so it's not a compile-time constant *)
    true

let make_binding penv (global : Global_module.t) (impl : CU.t option) : binding =
  let name = Global_module.to_name global in
  if need_local_ident penv global
  then Runtime_parameter (Ident.create_local_binding_for_global name)
  else
    let unit_from_cmi =
      match impl with
      | Some unit -> unit
      | None ->
          Misc.fatal_errorf_doc
            "Can't bind a parameter statically:@ %a"
            Global_module.print global
    in
    let unit =
      match global.visible_args with
      | [] ->
          (* Make sure the names are consistent up to the pack prefix *)
          assert (CU.Name.equal
                    (CU.name unit_from_cmi)
                    (CU.Name.of_head_of_global_name name));
          assert (not (CU.is_instance unit_from_cmi));
          unit_from_cmi
      | _ ->
          (* Make sure the unit isn't supposed to be packed *)
          assert (not (CU.is_packed unit_from_cmi));
          CU.of_complete_global_exn global
    in
    Constant unit

type address =
  | Aunit of Compilation_unit.t * Mode.With_regionality.l
  | Alocal of Ident.t
  | Adot of address * Types.module_representation * int

type 'a sig_reader =
  Subst.Lazy.persistent_signature
  -> Global_module.Name.t
  -> Shape.Uid.t
  -> shape:Shape.t
  -> address:address
  -> flags:Cmi_format.pers_flags list
  -> 'a

(* Add a persistent structure to the hash table and bind it in the [Env].
   Checks that OCaml source is allowed to refer to this module. *)

let acknowledge_new_pers_struct penv modname pers_name val_of_pers_sig short_path_comps =
  let {persistent_structures; locals_bound_to_runtime_parameters; _} = penv in
  let import = pers_name.pn_import in
  let global = pers_name.pn_global in
  let signature, mode = pers_name.pn_sign in
  let mode =
    if import.imp_include_flags.cmx_guaranteed then mode
    else
      (* Without a guaranteed [.cmx], the unit is not available for
         compile-time evaluation, so its staticity is forced to [Dynamic]
         regardless of what the [.cmi] claims. *)
      Mode.With_regionality.join
        [ mode;
          Mode.With_regionality.min_with_monadic Staticity
            (Mode.Staticity.of_const
               ~hint:(Cmx_not_guaranteed import.imp_impl)
               Mode.Staticity.Dynamic) ]
  in
  let sign = signature, mode in
  let is_param = import.imp_is_param in
  let impl = import.imp_impl in
  let filename = import.imp_filename in
  let uid = import.imp_uid in
  let flags = import.imp_flags in
  begin match is_param, is_registered_parameter_import penv modname with
  | true, false ->
      error (Illegal_import_of_parameter(modname, filename))
  | false, true ->
      error (Not_compiled_as_parameter modname)
  | true, true
  | false, false -> ()
  end;
  let binding = make_binding penv global impl in
  let address : address =
    match binding with
    | Runtime_parameter id -> Alocal id
    | Constant unit -> Aunit (unit, mode)
  in
  let shape =
    match import.imp_impl, import.imp_params with
    | Some unit, [] -> Shape.for_persistent_unit (CU.full_path_as_string unit)
    | _, _ ->
        (* TODO Implement shapes for parameters and parameterised modules *)
        Shape.error ~uid "parameter or parameterised module"
  in
  let pm = val_of_pers_sig sign modname uid ~shape ~address ~flags in
  let ps =
    { ps_name_info = pers_name;
      ps_binding = binding;
      ps_val = pm;
      ps_canonical = true;
    }
  in
  Hashtbl.add persistent_structures modname ps;
  register_pers_for_short_paths penv modname ps (short_path_comps modname pm);
  begin match binding with
  | Runtime_parameter id -> Ident.Tbl.add locals_bound_to_runtime_parameters id ()
  | Constant _ -> ()
  end;
  ps

let acknowledge_pers_struct penv modname pers_name val_of_pers_sig short_path_comps =
  (* This is the same dance that [acknowledge_pers_name] does. See comments
     there. *)
  let {persistent_structures; _} = penv in
  let canonical_modname = Global_module.to_name pers_name.pn_global in
  let ps =
    match Hashtbl.find_opt persistent_structures canonical_modname with
    | Some ps -> ps
    | None ->
        acknowledge_new_pers_struct penv canonical_modname pers_name
          val_of_pers_sig short_path_comps
  in
  if not (Global_module.Name.equal modname canonical_modname) then
    Hashtbl.add persistent_structures modname { ps with ps_canonical = false };
  ps

let read_pers_struct penv check intf cmi =
  let pers_name =
    read_pers_name penv check intf cmi ~allow_excess_args:false
  in
  pers_name.pn_sign

let find_pers_struct
    ~allow_hidden penv val_of_pers_sig short_path_comps ~check name ~allow_excess_args =
  let {persistent_structures; _} = penv in
  match Hashtbl.find persistent_structures name with
  | ps -> check_visibility ~allow_hidden ps.ps_name_info.pn_import; ps
  | exception Not_found ->
      let pers_name =
        find_pers_name ~allow_hidden penv ~check name ~allow_excess_args
      in
      acknowledge_pers_struct penv name pers_name val_of_pers_sig short_path_comps

let describe_prefix ppf prefix =
  if CU.Prefix.is_empty prefix then
    Format_doc.fprintf ppf "outside of any package"
  else
    Format_doc.fprintf ppf "package %a" CU.Prefix.print prefix

(* Emits a warning if there is no valid cmi for name *)
let check_pers_struct ~allow_hidden penv f1 f2 ~loc name =
  let name_as_string = CU.Name.to_string (CU.Name.of_head_of_global_name name) in
  try
    ignore (find_pers_struct ~allow_hidden penv f1 f2 ~check:false name
              ~allow_excess_args:true)
  with
  | Not_found ->
      let warn = Warnings.No_cmi_file(name_as_string, None) in
        Location.prerr_warning loc warn
  | Magic_numbers.Cmi.Error err ->
      let msg = Format.asprintf "%a"
          Magic_numbers.Cmi.report_error err in
      let warn = Warnings.No_cmi_file(name_as_string, Some msg) in
        Location.prerr_warning loc warn
  | Error err ->
      let msg =
        match err with
        | Illegal_renaming(name, ps_name, filename) ->
            Format_doc.doc_printf
              " %a@ contains the compiled interface for @ \
               %a when %a was expected"
              Location.Doc.quoted_filename filename
              CU.Name.print_as_inline_code ps_name
              CU.Name.print_as_inline_code name
        | Inconsistent_import _ ->
            (* Can't be raised by [find_pers_struct ~check:false] *)
            assert false
        | Need_recursive_types name ->
            Format_doc.doc_printf
              "%a uses recursive types"
              CU.Name.print_as_inline_code name
        | Direct_reference_from_wrong_package (unit, _filename, prefix) ->
            Format_doc.doc_printf "%a is inaccessible from %a"
              CU.print_as_inline_code unit
              describe_prefix prefix
        | Illegal_import_of_parameter (name, _) ->
            Format_doc.doc_printf "%a is a parameter"
              (Style.as_inline_code Global_module.Name.print) name
        | Not_compiled_as_parameter name ->
            Format_doc.doc_printf "%a should be a parameter but isn't"
              (Style.as_inline_code Global_module.Name.print) name
        | Imported_module_has_unset_parameter { imported; parameter } ->
            Format_doc.doc_printf "%a requires argument for %a"
              (Style.as_inline_code Global_module.Name.print) imported
              (Style.as_inline_code Global_module.Parameter_name.print)
              parameter
        | Imported_module_has_no_such_parameter { imported; parameter; _ } ->
            Format_doc.doc_printf "%a has no parameter %a"
              CU.Name.print_as_inline_code imported
              (Style.as_inline_code Global_module.Parameter_name.print)
              parameter
        | Not_compiled_as_argument { value; _ } ->
            Format_doc.doc_printf "%a is not compiled as an argument"
              (Style.as_inline_code Global_module.Name.print) value
        | Argument_type_mismatch { value; expected; actual; _ } ->
            Format_doc.doc_printf "%a implements %a, not %a"
              (Style.as_inline_code Global_module.Name.print) value
              (Style.as_inline_code Global_module.Parameter_name.print) actual
              (Style.as_inline_code Global_module.Parameter_name.print) expected
        | Unbound_module_as_argument_value { value; _ } ->
            Format_doc.doc_printf "Can't find argument %a"
              (Style.as_inline_code Global_module.Name.print) value
        | Recorded_cmi_unavailable { cmi_path; _ } ->
            Format_doc.doc_printf "its recorded location %a is unavailable"
              Location.Doc.quoted_filename cmi_path
        | Pending_imports { intf; _ } ->
            Format_doc.doc_printf
              "the imports of %a are left to be checked"
              CU.Name.print_as_inline_code intf
      in
      let msg = Format_doc.(asprintf "%a" pp_doc) msg in
      let warn = Warnings.No_cmi_file(name_as_string, Some msg) in
        Location.prerr_warning loc warn

let read penv intf a =
  read_pers_struct penv true intf a

let read_cmi_file penv ~cmx_guaranteed filename =
  let cmi = Cmi_cache.read filename in
  let unit_name = cmi.cmi_name in
  let modname = CU.Name.to_global_name unit_name in
  add_import penv unit_name;
  (* Register as hidden so that direct user-code references to the module
     are still reported as unbound; only transitive lookups can reach it. *)
  let pers_sig =
    { Persistent_signature.filename; cmi;
      include_flags = { visibility = Hidden; cmx_guaranteed };
      manifest_location = None }
  in
  let import = acknowledge_import penv ~check:true unit_name pers_sig in
  let pers_name =
    acknowledge_pers_name penv true modname import ~allow_excess_args:false
  in
  modname, pers_name.pn_sign

let find ~allow_hidden penv f1 f2 name ~allow_excess_args =
  (find_pers_struct ~allow_hidden ~allow_excess_args penv f1 f2 ~check:true
     name).ps_val

let check ~allow_hidden penv f1 f2 ~loc name =
  let {persistent_structures; _} = penv in
  let persistent_structure_visible =
    match Hashtbl.find persistent_structures name with
    | ps ->
        begin
          match
            check_visibility ~allow_hidden ps.ps_name_info.pn_import
          with
        | () -> true
        | exception Not_found -> false
        end
    | exception Not_found -> false
  in
  if not persistent_structure_visible then begin
    (* PR#6843: record the weak dependency ([add_import]) regardless of
       whether the check succeeds, to help make builds more
       deterministic. *)
    add_imports_in_name penv name;
    let _ : Global_module.t =
      (* Record an overapproximation of the elaborated form of this name so that
         substitution will work when the signature we're compiling is imported
         later *)
      approximate_global_by_name penv name
    in
    if (Warnings.is_active (Warnings.No_cmi_file("", None))) then
      !add_delayed_check_forward
        (fun () -> check_pers_struct ~allow_hidden penv f1 f2 ~loc name)
  end

let crc_of_unit penv name =
  match Consistbl.find penv.crc_units (CU.Name.Found.without_cmi_path name) with
  | Some ((), crc) -> crc
  | None ->
    let import =
      find_import ~allow_hidden:true penv ~check:true
        (CU.Name.Found.without_cmi_path name)
    in
    import.imp_crc

let extract_imports {imported_units; crc_units; _} =
  Consistbl.extract
    (List.map CU.Name.Found.without_cmi_path
       (CU.Name.Set.elements !imported_units))
    crc_units

(* Loads the interfaces recorded with a location, which checks their imports,
   until none is left to be loaded. *)
let rec resolve_pending_imports penv =
  let pending =
    List.filter_map
      (fun (found, crc) ->
         match crc, CU.Name.Found.cmi_path found with
         | None, _ | _, None -> None
         | Some _, Some cmi_path ->
           match find_import_info_in_cache penv (CU.Name.Found.intf found) with
           | Some _ -> None
           | None -> Some (found, cmi_path))
      (extract_imports penv)
  in
  if not (List.is_empty pending) then begin
    List.iter
      (fun (found, cmi_path) ->
         match find_import ~allow_hidden:true penv ~check:true found with
         | (_ : import) -> ()
         | exception Not_found ->
           let intf = CU.Name.Found.intf found in
           error (Pending_imports { intf; cmi_path }))
      pending;
    resolve_pending_imports penv
  end

(* Without -persistent-deps, the dependencies are not necessarily available
   where the artifact with these imports is used, so no check is left pending
   and no location is recorded. *)
let imports penv =
  if not !Clflags.persistent_deps then resolve_pending_imports penv;
  List.map
    (fun (found, crc) ->
       match crc with
       | None -> Import_info.Intf.create_alias (CU.Name.Found.intf found)
       | Some ((), crc) ->
         let found =
           if !Clflags.persistent_deps
           then found
           else CU.Name.Found.without_cmi_path (CU.Name.Found.intf found)
         in
         Import_info.Intf.create_loaded found ~crc)
    (extract_imports penv)

let require_intf_for_quote {quoted_intfs; _} name =
  quoted_intfs := CU.Name.Set.add name !quoted_intfs

let quoted_intfs { quoted_intfs; _ } = !quoted_intfs

let loaded_transitive_dependencies penv intfs =
  let names = ref Compilation_unit.Name.Set.empty in
  let rec add_loaded_deps name =
    match find_import_info_in_cache penv name with
    | None -> ()
    | Some { imp_crcs; _ } ->
      if not (CU.Name.Set.mem name !names)
      then (
        names := CU.Name.Set.add name !names;
        Array.iter
          (fun import_info -> add_loaded_deps (Import_info.name import_info))
          imp_crcs)
  in
  Compilation_unit.Name.Set.iter add_loaded_deps intfs;
  !names

let find_import penv modname =
  find_import ~allow_hidden:true penv ~check:true
    (CU.Name.Found.without_cmi_path modname)

let require_impl_for_quote {quoted_impls; _} name =
  quoted_impls := CU.Set.add name !quoted_impls

let quoted_impls {quoted_impls; _} = !quoted_impls

let is_imported_parameter penv modname =
  match find_info_in_cache penv modname with
  | Some pers_struct -> pers_struct.ps_name_info.pn_import.imp_is_param
  | None -> false

let runtime_parameter_bindings {persistent_structures; _} =
  (* This over-approximates the runtime parameters that are actually needed:
     some modules get looked at during type checking but aren't relevant to
     generated lambda code. This is increasingly true with modes and layouts: we
     might need to check [P.t]'s layout but never end up using [P] directly, in
     which case `P` will end up a runtime parameter that's not needed.

     On the other hand, extra parameters here don't necessarily hurt much: they
     make [-instantiate] work harder but inlining should eliminate the actual
     runtime performance hit. If we do end up caring, probably what we need is
     to coordinate with [Translmod] so that we're asking "what all did we access
     during lambda generation?" rather than "what all did anyone ask about
     ever?". *)
  persistent_structures
  |> Hashtbl.to_seq_values
  |> Seq.filter_map
        (fun ps ->
           match ps.ps_binding with
           | Runtime_parameter local_ident ->
               if ps.ps_canonical then
                 Some (ps.ps_name_info.pn_global, local_ident)
               else
                 (* This is a forward from a non-canonical name, not an entry we
                    need to keep *)
                 None
           | Constant _ -> None)
  |> List.of_seq

let is_bound_to_runtime_parameter {locals_bound_to_runtime_parameters; _} id =
  Ident.Tbl.mem locals_bound_to_runtime_parameters id

let parameters {param_imports; _} =
  Param_set.elements !param_imports

let looked_up {persistent_structures; _} modname =
  Hashtbl.mem persistent_structures modname

let is_imported_opaque {imported_opaque_units; _} s =
  CU.Name.Set.mem s !imported_opaque_units

let make_cmi penv modname kind sign alerts =
  let flags =
    List.concat [
      if !Clflags.recursive_types then [Cmi_format.Rectypes] else [];
      if !Clflags.opaque then [Cmi_format.Opaque] else [];
      [Alerts alerts];
    ]
  in
  let params =
    (* Needs to be consistent with [Translmod] *)
    parameters penv
  in
  (* Need to calculate [params] before these since [global_of_global_name] has
     side effects *)
  let crcs = imports penv in
  let globals =
    Hashtbl.to_seq_values penv.globals
    |> Seq.filter_map
         (fun { gn_global; _ } ->
            let global, _precision = gn_global in
            if Global_module.is_complete global then
              (* The globals we need to remember here are the ones that are
                 relevant for substitution. A complete global is precisely one
                 for which no further substitutions can apply. *)
              None
            else Some gn_global)
    |> Array.of_seq
  in
  {
    cmi_name = modname;
    cmi_kind = kind;
    cmi_globals = globals;
    cmi_sign = sign;
    cmi_params = params;
    cmi_crc = Cmi_format.dummy_crc;
    cmi_crcs = Array.of_list crcs;
    cmi_flags = flags
  }

let save_cmi penv psig =
  let { Persistent_signature.filename; cmi; _ } = psig in
  Misc.try_finally (fun () ->
      let {
        cmi_name = modname;
        cmi_flags = flags;
      } = cmi in
      let crc =
        output_to_file_via_temporary (* see MPR#7472, MPR#4991 *)
          ~mode: [Open_binary] filename
          (fun temp_filename oc -> output_cmi temp_filename oc cmi) in
      (* Enter signature in consistbl so that imports() and crc_of_unit() will
         also return its crc *)
      save_import penv crc modname flags filename
    )
    ~exceptionally:(fun () -> remove_file filename)

let report_error_doc ppf =
  let open Format_doc in
  function
  | Illegal_renaming(modname, ps_name, filename) -> fprintf ppf
      "Wrong file naming: %a@ contains the compiled interface for@ \
       %a when %a was expected"
      Location.Doc.quoted_filename filename
      CU.Name.print_as_inline_code ps_name
      CU.Name.print_as_inline_code modname
  | Inconsistent_import(name, source1, source2) -> fprintf ppf
      "@[<hov>The files %a@ and %a@ \
              make inconsistent assumptions@ over interface %a@]"
      Location.Doc.quoted_filename source1
      Location.Doc.quoted_filename source2
      CU.Name.print_as_inline_code name
  | Need_recursive_types(import) ->
      fprintf ppf
        "@[<hov>Invalid import of %a, which uses recursive types.@ \
         The compilation flag %a is required@]"
        CU.Name.print_as_inline_code import
        Style.inline_code "-rectypes"
  | Direct_reference_from_wrong_package(unit, filename, prefix) ->
      fprintf ppf
        "@[<hov>Invalid reference to %a (in file %s) from %a.@ %s]"
        CU.print_as_inline_code unit
        filename
        describe_prefix prefix
        "Can only access members of this library's package or a containing package"
  | Illegal_import_of_parameter(modname, filename) ->
      fprintf ppf
        "@[<hov>The file %a@ contains the interface of a parameter.@ \
         %a@ is not declared as a parameter for the current unit.@]@.\
         @[<hov>@{<hint>Hint@}: \
           @[<hov>Compile the current unit with \
           @{<inline_code>-parameter %a@}.@]@]"
        Location.Doc.quoted_filename filename
        (Style.as_inline_code Global_module.Name.print) modname
        Global_module.Name.print modname
  | Not_compiled_as_parameter modname ->
      fprintf ppf
        "@[<hov>The module %a@ is a parameter but is not declared as such for the \
         current unit.@]@.\
         @[<hov>@{<hint>Hint@}: \
           @[<hov>Compile the current unit with @{<inline_code>-parameter \
           %a@}.@]@]"
        (Style.as_inline_code Global_module.Name.print) modname
        Global_module.Name.print modname
  | Imported_module_has_unset_parameter
        { imported = modname; parameter = param } ->
      fprintf ppf
        "@[<hov>The module %a@ is not accessible because it takes %a@ \
         as a parameter and the current unit does not.@]@.\
         @[<hov>@{<hint>Hint@}: \
           @[<hov>Pass @{<inline_code>-parameter %a@}@ to add %a@ as a parameter@ \
           of the current unit.@]@]"
        (Style.as_inline_code Global_module.Name.print) modname
        (Style.as_inline_code Global_module.Parameter_name.print) param
        Global_module.Parameter_name.print param
        (Style.as_inline_code Global_module.Parameter_name.print) param
  | Imported_module_has_no_such_parameter
        { valid_parameters; imported = modname; parameter = param; value = _; } ->
      let pp_hint ppf () =
        match valid_parameters with
        | [] ->
            fprintf ppf
              "Compile %a@ with @{<inline_code>-parameter %a@}@ to make it a \
               parameter."
              CU.Name.print_as_inline_code modname
              Global_module.Parameter_name.print param
        | _ ->
          let print_params =
            Format_doc.pp_print_list ~pp_sep:Format_doc.pp_print_space
              (Style.as_inline_code Global_module.Parameter_name.print)
          in
          fprintf ppf "Parameters for %a:@ @[<hov>%a@]"
            CU.Name.print_as_inline_code modname
            print_params valid_parameters
      in
      fprintf ppf
        "@[<hov>The module %a@ has no parameter %a.@]@.\
         @[<hov>@{<hint>Hint@}: @[<hov>%a@]@]"
        CU.Name.print_as_inline_code modname
        (Style.as_inline_code Global_module.Parameter_name.print ) param
        pp_hint ()
  | Not_compiled_as_argument { param; value; filename } ->
      fprintf ppf
        "@[<hov>The module %a@ cannot be used as an argument for parameter \
           %a.@]@.\
         @[<hov>@{<hint>Hint@}: \
           @[<hov>Compile %a@ with @{<inline_code>-as-argument-for %a@}.@]@]"
        (Style.as_inline_code Global_module.Name.print) value
        (Style.as_inline_code Global_module.Parameter_name.print ) param
        (Style.as_inline_code Location.Doc.filename) filename
        Global_module.Parameter_name.print param
  | Argument_type_mismatch { value; filename; expected; actual; } ->
      fprintf ppf
        "@[<hov>The module %a@ is used as an argument for the parameter %a@ \
         but %a@ is an argument for %a.@]@.\
         @[<hov>@{<hint>Hint@}: \
           @[<hov>%a@ was compiled with \
             @{<inline_code>-as-argument-for %a@}.@]@]"
        (Style.as_inline_code Global_module.Name.print) value
        (Style.as_inline_code Global_module.Parameter_name.print ) expected
        (Style.as_inline_code Global_module.Name.print) value
        (Style.as_inline_code Global_module.Parameter_name.print ) actual
        (Style.as_inline_code Location.Doc.filename) filename
        Global_module.Parameter_name.print expected
  | Unbound_module_as_argument_value { instance; value } ->
      fprintf ppf
        "@[<hov>Unbound module %a@ in instance %a@]"
        (Style.as_inline_code Global_module.Name.print) value
        (Style.as_inline_code Global_module.Name.print) instance
  | Recorded_cmi_unavailable { intf; cmi_path; filename } ->
      fprintf ppf
        "@[<hov>The compiled interface for %a@ was recorded at %a@ \
         relative to the manifest files root,@ but %t.@]"
        CU.Name.print_as_inline_code intf
        Location.Doc.quoted_filename cmi_path
        (fun ppf ->
           match filename with
           | None ->
               fprintf ppf "no manifest files root is set@ (%a)"
                 Style.inline_code "MANIFEST_FILES_ROOT"
           | Some filename ->
               fprintf ppf "%a@ does not exist"
                 Location.Doc.quoted_filename filename)
  | Pending_imports { intf; cmi_path } ->
      fprintf ppf
        "@[<hov>The imports of interface %a@ are left to be checked,@ but \
         its compiled interface is not in the load path.@ It was recorded \
         at %a@ relative to the manifest files root@ (see %a).@]"
        CU.Name.print_as_inline_code intf
        Location.Doc.quoted_filename cmi_path
        Style.inline_code "-use-persistent-deps"

let () =
  Location.register_error_of_exn
    (function
      | Error err ->
          (* Note that this module don't have location info in its errors, since
             (unlike [Env]) it doesn't take [Location.t]s as arguments. However,
             [Env] is often able to add location info to our errors by
             re-raising them with the [Env.Error_from_persistent_env]
             constructor. *)
          Some (Location.error_of_printer_file report_error_doc err)
      | _ -> None
    )

(* helper for merlin *)

let with_cmis penv f x =
  Misc.(protect_refs
          [R (penv.can_load_cmis, Can_load_cmis)]
          (fun () -> f x))

let forall ~found ~invalid ~missing t =
  Std.Hashtbl.forall t.imports (fun name -> function
      | Missing _ -> missing name
      | Found import ->
        found name import.imp_filename import.imp_cmi_name
      | Invalid import ->
        invalid name import.imp_filename import.imp_cmi_name
    )

let report_error = Format_doc.compat report_error_doc
