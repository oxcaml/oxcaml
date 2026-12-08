(* CLI info for the [Arg] module. *)
let flags : (string * Arg.spec * string) list = []
let description : string = "Extract a matching `.cmti` and `.cmt` to Lean";;

(* Check that the [.cmti] and [.cmt] file discuss the same source code. *)
let check_from_same_compilation_unit
    (cmti : Cmt_format.cmt_infos) (cmt : Cmt_format.cmt_infos) : unit =
  let compilation_unit_name = Compilation_unit.name cmt.cmt_modname in
  let find_same_unit (import_info : Import_info.t) =
    let import_info_name = Import_info.name import_info in
    if Compilation_unit.Name.equal import_info_name compilation_unit_name
    then Import_info.crc import_info
    else None
  in
  let compilation_unit_in_cmt = Array.find_map find_same_unit cmt.cmt_imports in
  match cmti.cmt_interface_digest, compilation_unit_in_cmt with
  | Some intf, Some impl when Digest.equal intf impl -> ()
  | _, _ ->
    raise
      ( Error.Message
          "`.cmti` and `.cmt` were compiled from different units" )

let rehydrate =
  let env _ env =
    Envaux.reset_cache ~preserve_persistent_env:true;
    Envaux.env_of_only_summary ~allow_missing_modules:true env
  in
  { Tast_mapper.default with env }

let get_intf_from_cmti (cmti : Cmt_format.cmt_infos)
    : Typedtree.signature =
  begin match cmti.cmt_annots with
  | Interface signature ->
    rehydrate.signature rehydrate signature
  | Functorize
  | Implementation _
  | Packed _
  | Partial_implementation _
  | Partial_interface _
    -> raise (Error.Message "input `.cmti` must come from a full `.mli` file")
  end

let get_impl_from_cmt (cmt : Cmt_format.cmt_infos)
    : Typedtree.structure =
  begin match cmt.cmt_annots with
  | Implementation structure -> structure
  | Functorize
  | Interface _
  | Packed _
  | Partial_implementation _
  | Partial_interface _
    -> raise (Error.Message "input `.cmt` must come from a full `.ml` file")
  end

let get_lambda_implementation_from_typedtree_implementation
    (intf : Typedtree.signature)
    (cmt : Cmt_format.cmt_infos)
    (structure : Typedtree.structure)
    : Lambda.lambda =
  let structure = rehydrate.structure rehydrate structure in
  List.iter
    (fun (item : Typedtree.structure_item) ->
       match item.str_desc with
       | Tstr_attribute attribute ->
         Builtin_attributes.parse_standard_implementation_attributes attribute
       | _ -> ())
    structure.str_items;
  (* Reorder fields in the [.ml] as necessary to match the [.mli]. *)
  let (coercion, _) : (Typedtree.module_coercion * Shape.t) =
    let mode = Persistent_env.mode_pers_mod Dynamic in
    Includemod.compunit
      (Envaux.env_of_only_summary cmt.cmt_initial_env)
      ~mark:false
      (Option.value cmt.cmt_sourcefile ~default:"")
      ~modes:(Includecore.Specific ((mode, None), mode))
      structure.str_type "(inferred signature)" intf.sig_type Shape.dummy_mod
  in
  let { code = tlambda; _ } : Lambda.program =
    Translmod.transl_implementation cmt.cmt_modname
      (structure, coercion, None) ~loc:Location.none
  in
  (*
  let cu_static_data (compilation_unit : Compilation_unit.t) : 'a =
    Compilation_unit.full_path_as_string compilation_unit
    |> Printf.sprintf "Cross-module static evaluation not yet supported: %s"
    |> fun message -> raise (Error.Message message)
  in
  let (_, rawlambda) : (Slambda.CU_data.t * Lambda.lambda) =
    Slambda.eval ~cu_static_data tlambda
  in
  let without_tail_mod_cons
      ({ kind; params; return; body; attr; loc; mode; ret_mode; yielding }
        : Lambda.lfunction)
      : Lambda.lfunction =
    Lambda.lfunction' ~kind ~params ~return ~body
      ~attr:{ attr with tmc_candidate = false } ~loc ~mode ~ret_mode
    |> Lambda.lfunction_with_yielding yielding
  in
  let disable_tail_mod_cons : Lambda.lambda -> Lambda.lambda =
    Lambda.map (function
      | Lfunction lfun -> Lfunction (without_tail_mod_cons lfun)
      | Lletrec (bindings, body) ->
        let binding (binding : Lambda.rec_binding) : Lambda.rec_binding =
          { binding with def = without_tail_mod_cons binding.def }
        in
        Lletrec (List.map binding bindings, body)
      | lambda -> lambda)
  in
  Simplif.simplify_lambda (disable_tail_mod_cons rawlambda)
    ~restrict_to_upstream_dwarf:!Clflags.restrict_to_upstream_dwarf
    ~gdwarf_may_alter_codegen:false
  *)
  tlambda

let all_imports (cmt : Cmt_format.cmt_infos) : string list =
  let self = Compilation_unit.name cmt.cmt_modname in
  Array.to_list cmt.cmt_imports
  |> List.filter_map (fun import_info ->
    let name = Import_info.name import_info in
    if
      not (Compilation_unit.Name.equal name self) &&
      Option.is_some (Import_info.crc import_info)
    then Some (Compilation_unit.Name.to_string name)
    else None)

(* Write [json] to [filename_without_extension], extending it with [suffix]. *)
let write_json_to_file (filename : string) (json : Json.t) : unit =
  let write channel =
    Format.fprintf (Format.formatter_of_out_channel channel) "%a@."
      (Json.print ~mode:Pretty) json
  in
  Out_channel.with_open_text filename write

let lean_file_contents ~(imports : string list) : string =
  let import (name : string) : string =
    "import extracted_oxcaml_" ^ String.uncapitalize_ascii name ^ "\n"
  in
  "import Oxbow.BuildSystem\n"
  ^ String.concat "" (List.map import imports)
  ^ "\n_do_not_use_this_outside_automatically_generated_files%\n"

let map_implementations_to_interface_declarations
    ~(cmt : Cmt_format.cmt_infos)
    ~(cmti : Cmt_format.cmt_infos)
    : Typedtree.item_declaration Shape.Uid.Map.t =
  List.fold_left
    (fun acc (kind, impl_uid, intf_uid) ->
       begin match kind with
      | Cmt_format.Definition_to_declaration ->
        begin match Shape.Uid.Tbl.find_opt cmti.cmt_uid_to_decl intf_uid with
        | Some intf_decl -> Shape.Uid.Map.add impl_uid intf_decl acc
        | None -> acc
        end
      | _ -> acc
       end)
    Shape.Uid.Map.empty
    cmt.cmt_declaration_dependencies

let map_binder_uids_to_types
    (structure : Typedtree.structure)
    : Types.type_expr Shape.Uid.Tbl.t =
  let tbl = Shape.Uid.Tbl.create 0 in
  let add (uid : Shape.Uid.t) (ty : Types.type_expr) : unit =
    if Shape.Uid.for_actual_declaration uid
    then Shape.Uid.Tbl.replace tbl uid ty
  in
  let pat
      (type k)
      (iterator : Tast_iterator.iterator)
      (pattern : k Typedtree.general_pattern)
      : unit =
    Typedtree.pat_bound_idents_full pattern
    |> List.iter (fun (_, _, ty, uid, _) -> add uid ty);
    Tast_iterator.default_iterator.pat iterator pattern
  in
  let expr
      (iterator : Tast_iterator.iterator)
      (expr : Typedtree.expression)
      : unit =
    begin match expr.exp_desc with
    | Texp_function { params; _ } ->
      List.iter
        (fun ({ fp_param_debug_uid; fp_kind; _ } : Typedtree.function_param) ->
           begin match fp_kind with
           | Tparam_pat pat -> pat.pat_type
           | Tparam_optional_default (pat, _, _) ->
             Predef.type_option pat.pat_type
           end
           |> add fp_param_debug_uid)
        params
    | _ -> ()
    end;
    Tast_iterator.default_iterator.expr iterator expr
  in
  let iterator = { Tast_iterator.default_iterator with pat; expr } in
  iterator.structure iterator structure;
  tbl

let synthetically_opaque_modules : Types.module_type Ident.Tbl.t =
  Ident.Tbl.create 0

let create_synthetically_opaque_module_desc
    (module_type : Types.module_type)
    : Typedtree.module_expr_desc =
  (* NOT SAFE FOR CONCURRENT USE! *)
  let id =
    let nth = Ident.Tbl.length synthetically_opaque_modules in
    "oxbow_opaque_module_" ^ Int.to_string nth
    |> Ident.create_persistent
  in
  Ident.Tbl.replace synthetically_opaque_modules id module_type;
  let desc : Types.value_description =
    { val_type = Predef.type_unit
    ; val_modalities = Mode.Modality.undefined
    ; val_kind = Val_reg (Representable Jkind.Sort.scannable)
    ; val_lpoly = Types.Lpoly.determined []
    ; val_loc = Location.none
    ; val_zero_alloc = Zero_alloc.default
    ; val_attributes = []
    ; val_uid = Shape.Uid.internal_not_actually_unique
    }
  in
  let expression : Typedtree.expression =
    { exp_desc =
        Typedtree.Texp_ident
          { path = Pident id
          ; lid = Location.mknoloc (Longident.Lident (Ident.name id))
          ; desc
          ; kind = Id_value
          ; unique_use = Typedtree.aliased_many_use
          ; staticity = Mode.Staticity.(disallow_left legacy)
          ; mode = Mode.With_regionality.(disallow_right legacy)
          }
    ; exp_loc = Location.none
    ; exp_extra = []
    ; exp_type = Predef.type_unit
    ; exp_env =
        Env.add_value ~mode:Mode.With_regionality.legacy id desc Env.empty
    ; exp_attributes = []
    }
  in
  Tmod_unpack (expression, module_type)

let seal_modules : Tast_mapper.mapper =
  let module_expr _ (m : Typedtree.module_expr) =
    (* CR wsturgeon: enqueue this module/type pair instead of dropping it! *)
    { m with mod_desc = create_synthetically_opaque_module_desc m.mod_type }
  in
  { Tast_mapper.default with module_expr }

(* Handle the user's supplied filenames. *)
let run ~(cmti_filename : string) ~(cmt_filename : string) : unit =
  if Filename.extension cmti_filename <> ".cmti" then
    raise (Error.Message "first input file extension must be `.cmti`");
  if Filename.extension cmt_filename <> ".cmt" then
    raise (Error.Message "second input file extension must be `.cmt`");
  let cmti = Cmt_format.read_cmt cmti_filename in
  let cmt = Cmt_format.read_cmt cmt_filename in
  check_from_same_compilation_unit cmti cmt;
  Load_path.init ~auto_include:Load_path.no_auto_include
    ~visible:cmt.cmt_loadpath.visible ~hidden:cmt.cmt_loadpath.hidden;
  let _map_from_implementation_uids_to_interface_declarations =
    map_implementations_to_interface_declarations ~cmt ~cmti
  in
  let intf = get_intf_from_cmti cmti in
  let raw_typedtree_impl = get_impl_from_cmt cmt in
  let typedtree_impl = seal_modules.structure seal_modules raw_typedtree_impl in
  let map_from_uid_to_type = map_binder_uids_to_types typedtree_impl in
  let impl =
    get_lambda_implementation_from_typedtree_implementation
      intf
      cmt
      typedtree_impl
  in
  let imports =
    all_imports cmti @ all_imports cmt
    |> List.sort_uniq String.compare
  in
  let intf = Convert.intf intf in
  let impl =
    Convert.impl impl ~map_from_uid_to_type
      ~env:(rehydrate.env rehydrate typedtree_impl.str_final_env)
      ~inferred_signature:typedtree_impl.str_type
      ~synthetically_opaque_modules
  in
  let filepath = Filename.remove_extension cmt_filename in
  let intf_filepath = filepath ^ ".intf.json" in
  let impl_filepath = filepath ^ ".impl.json" in
  let lean_filepath =
    "extracted_oxcaml_" ^ (Filename.basename filepath) ^ ".lean"
    |> Filename.concat (Filename.dirname cmt_filename)
  in
  Serialize.intf intf |> write_json_to_file intf_filepath;
  Serialize.impl impl |> write_json_to_file impl_filepath;
  Out_channel.with_open_text lean_filepath (fun channel ->
    Out_channel.output_string channel (lean_file_contents ~imports))

(* Parse command-line arguments and invoke the main program behavior. *)
let main () : unit =
  try
    let filenames = ref [] in
    let add_filename filename = filenames := filename :: !filenames in
    Arg.parse_expand flags add_filename description;
    begin match !filenames with
    | [cmt_filename; cmti_filename] ->
      (* reversed! (because of [::] above) *)
      run ~cmti_filename ~cmt_filename
    | _ -> raise (Error.Message "expected exactly two files: `.cmti` then `.cmt`")
    end
  with
  | Error.Message message ->
    Printf.fprintf stderr "ERROR: %s\n%!" message;
    exit 2
  | exn ->
    Location.report_exception Format.err_formatter exn;
    exit 2

(* Run [main] immediately at toplevel. *)
let () = main ();;
