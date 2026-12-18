(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*           Nathanaëlle Courant, Pierre Chambart, OCamlPro               *)
(*                                                                        *)
(*   Copyright 2024 OCamlPro SAS                                          *)
(*   Copyright 2024 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

module PTA = Points_to_analysis
module UA = Unboxing_analysis
module Schemas = Datalog_helpers.Schemas

module Solution = struct
  type 'f t =
    { analysis_scope : Analysis_scope.t;
      has_usage : Schemas.N.t;
      has_source : Schemas.N.t;
      field_of_constructor_is_used : Schemas.NF.t;
      directly_called : Code_id.Set.t Or_unknown.t Code_id_or_name.Map.t;
      known_masks :
        (PTA.keep_or_delete list * PTA.returns_with_source)
        Code_id_or_name.Map.t;
      unknown_masks :
        (PTA.keep_or_delete list * PTA.returns_with_source) list
        Code_id_or_name.Map.t;
      unboxed_fields : UA.unboxed Code_id_or_name.Map.t;
      changed_representation :
        (UA.Changed_representation.t * Code_id_or_name.t) Code_id_or_name.Map.t;
      code_changes : UA.Code_changes.t;
      slot_offsets : Slot_offsets.result;
      types_rewrite_context :
        ('f, Types_rewriter.rewrite_context) Traverse.With_types.t;
      final_typing_env : ('f, typing_env) Traverse.With_types.t
    }

  let ids_for_export
      { analysis_scope = _;
        has_usage;
        has_source;
        field_of_constructor_is_used;
        directly_called;
        known_masks;
        unknown_masks;
        unboxed_fields;
        changed_representation;
        code_changes;
        slot_offsets = _;
        types_rewrite_context = Without_types;
        final_typing_env = Without_types
      } =
    let returns_with_source (_, (r : PTA.returns_with_source)) =
      match r with
      | All_returns_have_source -> Ids_for_export.empty
      | Returns_with_source r -> Schemas.F.ids_for_export r
    in
    (* Slots are not hashconsed, so the offsets need no renaming. *)
    Ids_for_export.union_list
      [ Schemas.N.ids_for_export has_usage;
        Schemas.N.ids_for_export has_source;
        Schemas.NF.ids_for_export field_of_constructor_is_used;
        Ids_for_export.ids_for_export_code_id_or_name_map returns_with_source
          known_masks;
        Ids_for_export.ids_for_export_code_id_or_name_map
          (fun l -> Ids_for_export.union_list (List.map returns_with_source l))
          unknown_masks;
        Ids_for_export.ids_for_export_code_id_or_name_map
          (fun (targets : _ Or_unknown.t) ->
            match targets with
            | Unknown -> Ids_for_export.empty
            | Known targets -> Ids_for_export.ids_for_export_code_id_set targets)
          directly_called;
        Ids_for_export.ids_for_export_code_id_or_name_map
          (UA.Unboxed_fields.ids_for_export Ids_for_export.singleton_variable)
          unboxed_fields;
        Ids_for_export.ids_for_export_code_id_or_name_map
          (fun (repr, allocation_point) ->
            Ids_for_export.add_code_id_or_name
              (UA.Changed_representation.ids_for_export repr)
              allocation_point)
          changed_representation;
        UA.Code_changes.ids_for_export code_changes ]

  let apply_renaming
      { analysis_scope;
        has_usage;
        has_source;
        field_of_constructor_is_used;
        directly_called;
        known_masks;
        unknown_masks;
        unboxed_fields;
        changed_representation;
        code_changes;
        slot_offsets;
        types_rewrite_context = Without_types;
        final_typing_env = Without_types
      } renaming =
    let returns_with_source ((x, (r : PTA.returns_with_source)) as p) renaming =
      match r with
      | All_returns_have_source -> p
      | Returns_with_source r ->
        let r' = Schemas.F.apply_renaming r renaming in
        if r == r' then p else x, PTA.Returns_with_source r'
    in
    { analysis_scope;
      has_usage = Schemas.N.apply_renaming has_usage renaming;
      has_source = Schemas.N.apply_renaming has_source renaming;
      field_of_constructor_is_used =
        Schemas.NF.apply_renaming field_of_constructor_is_used renaming;
      directly_called =
        Renaming.apply_code_id_or_name_map
          (fun targets renaming ->
            Or_unknown.map_sharing
              ~f:(Renaming.apply_code_id_set renaming)
              targets)
          renaming directly_called;
      known_masks =
        Renaming.apply_code_id_or_name_map returns_with_source renaming
          known_masks;
      unknown_masks =
        Renaming.apply_code_id_or_name_map
          (fun l renaming ->
            Misc.Stdlib.List.map_sharing
              (fun p -> returns_with_source p renaming)
              l)
          renaming unknown_masks;
      unboxed_fields =
        Renaming.apply_code_id_or_name_map
          (UA.Unboxed_fields.apply_renaming (fun var renaming ->
               Renaming.apply_variable renaming var))
          renaming unboxed_fields;
      changed_representation =
        Renaming.apply_code_id_or_name_map
          (fun (repr, allocation_point) renaming ->
            ( UA.Changed_representation.apply_renaming repr renaming,
              Renaming.apply_code_id_or_name renaming allocation_point ))
          renaming changed_representation;
      code_changes = UA.Code_changes.apply_renaming code_changes renaming;
      slot_offsets;
      types_rewrite_context = Without_types;
      final_typing_env = Without_types
    }
end

let fixpoint0 (graph : Global_flow_graph.graph) ~analysis_scope =
  let datalog = Global_flow_graph.to_datalog graph in
  let with_provenance = Flambda_features.debug_reaper "prov" in
  let stats =
    if with_provenance || Flambda_features.debug_reaper "stats"
    then Some (Datalog.Schedule.create_stats ~with_provenance datalog)
    else None
  in
  let db = PTA.perform_analysis datalog ?stats ~analysis_scope in
  let (unboxing : UA.result) = UA.perform_analysis db ?stats ~analysis_scope in
  Option.iter (Format.eprintf "%a@." Datalog.Schedule.print_stats) stats;
  if Flambda_features.debug_reaper "db"
  then Format.eprintf "%a@." Datalog.print db;
  unboxing

let fixpoint graph ~analysis_scope =
  if Flambda_features.debug_reaper "print-raw" then Dot_printer.print_dep graph;
  let solved_dep =
    Profile.record_call ~accumulate:true "solver" (fun () ->
        fixpoint0 graph ~analysis_scope)
  in
  if Flambda_features.debug_reaper "print-solved"
  then (
    Format.printf "RESULT@ %a@." Unboxing_analysis.pp_result solved_dep;
    Dot_printer.print_solved_dep solved_dep graph);
  solved_dep

let answer_call_queries db (applications : Traverse_acc.Applications.t) =
  Code_id_or_name.Map.fold
    (fun callee ({ known; unknown } : Traverse_acc.Applications.bounds)
         (~directly_called, ~known_masks, ~unknown_masks) ->
      let directly_called, known_masks =
        match known with
        | None -> directly_called, known_masks
        | Some width ->
          let name =
            Code_id_or_name.pattern_match' callee
              ~name:(fun name -> name)
              ~code_id:(fun _ ->
                Misc.fatal_errorf "Analysis: expected a named callee, found %a"
                  Code_id_or_name.print callee)
          in
          ( Code_id_or_name.Map.add callee
              (PTA.code_id_actually_directly_called db name)
              directly_called,
            Code_id_or_name.Map.add callee
              (PTA.arguments_used_by_known_arity_call db callee width)
              known_masks )
      in
      let unknown_masks =
        match unknown with
        | None -> unknown_masks
        | Some widths ->
          Code_id_or_name.Map.add callee
            (PTA.arguments_used_by_unknown_arity_call db callee widths)
            unknown_masks
      in
      ~directly_called, ~known_masks, ~unknown_masks)
    applications
    ( ~directly_called:Code_id_or_name.Map.empty,
      ~known_masks:Code_id_or_name.Map.empty,
      ~unknown_masks:Code_id_or_name.Map.empty )

let rewrite_kind_with_subkind (type f)
    (types_rewrite_context : (f, _) Traverse.With_types.t) =
  match types_rewrite_context with
  | With_types types_rewrite_context ->
    Types_rewriter.rewrite_kind_with_subkind types_rewrite_context
  | Without_types -> fun _ -> Types_rewriter.erase_subkind

let solve (type f) (problem : f Traverse.Problem.t)
    ~(analysis_scope : Analysis_scope.t) : f Solution.t =
  let { Traverse.Problem.deps;
        delayed_deps;
        code_deps;
        applications;
        all_sets_of_closures;
        final_typing_env;
        module_symbol;
        free_names;
        toplevel_return
      } =
    problem
  in
  (match analysis_scope with
  | Current_unit -> Global_flow_graph.add_any_usage deps toplevel_return
  | Lto_participants _ -> ());
  Traverse_acc.resolve_delayed_deps deps ~analysis_scope ~code_deps delayed_deps;
  let unboxing = fixpoint deps ~analysis_scope in
  let db = unboxing.db in
  let ~directly_called, ~known_masks, ~unknown_masks =
    answer_call_queries db applications
  in
  let types_rewrite_context =
    Traverse.With_types.map
      (Types_rewriter.prepare_rewrite_context unboxing)
      all_sets_of_closures
  in
  let code_changes =
    Unboxing_analysis.compute_code_changes unboxing ~analysis_scope
      ~rewrite_kind_with_subkind:
        (rewrite_kind_with_subkind types_rewrite_context)
      ~rewrite_result_types:(fun ~my_closure ~params ~results types ->
        match types_rewrite_context, final_typing_env with
        | Without_types, Without_types -> Or_unknown_or_bottom.Unknown
        | With_types types_rewrite_context, With_types old_typing_env ->
          Or_unknown_or_bottom.Ok
            (Types_rewriter.rewrite_result_types types_rewrite_context
               ~old_typing_env ~my_closure ~params ~results types))
      ~code_deps
  in
  let slot_offsets =
    Slot_offsets_analysis.compute ~free_names ~analysis_scope unboxing
  in
  let final_typing_env : (f, _) Traverse.With_types.t =
    match types_rewrite_context, final_typing_env, module_symbol with
    | Without_types, Without_types, Without_types -> Without_types
    | ( With_types types_rewrite_context,
        With_types final_typing_env,
        With_types unit_symbol ) ->
      let final_typing_env =
        Types_rewriter.rewrite_typing_env types_rewrite_context ~unit_symbol
          final_typing_env
      in
      let typing_acc = Typing_env.typing_acc final_typing_env in
      let typing_acc =
        Typing_acc.with_code_age_relation typing_acc
          (UA.rewrite_code_age_relation code_changes
             (Typing_acc.code_age_relation typing_acc))
      in
      With_types (Typing_env.with_typing_acc final_typing_env typing_acc)
  in
  { analysis_scope;
    has_usage = Datalog.get_table PTA.Relations.has_usage_tbl db;
    has_source = Datalog.get_table PTA.Relations.has_source_tbl db;
    field_of_constructor_is_used =
      Datalog.get_table PTA.Relations.field_of_constructor_is_used_tbl db;
    directly_called;
    known_masks;
    unknown_masks;
    unboxed_fields = unboxing.unboxed_fields;
    changed_representation = unboxing.changed_representation;
    code_changes;
    slot_offsets;
    types_rewrite_context;
    final_typing_env
  }

let get_unboxed_fields (solution : _ Solution.t) cn =
  Code_id_or_name.Map.find_opt cn solution.unboxed_fields

let get_changed_representation (solution : _ Solution.t) cn =
  Option.map fst
    (Code_id_or_name.Map.find_opt cn solution.changed_representation)

let has_use (solution : _ Solution.t) v =
  Code_id_or_name.Map.mem v solution.has_usage

type decision =
  | Keep
  | Delete
  | Unbox of Unboxing_analysis.unboxed

let get_decision solution name =
  let is_used =
    Name.pattern_match name
      ~symbol:(fun _ -> has_use solution (Code_id_or_name.name name))
      ~var:(fun var ->
        match Variable.kind var with
        (* CR ncourant: we should probably properly track regions *)
        | Region | Rec_info -> true
        | Value | Naked_number _ -> has_use solution (Code_id_or_name.name name))
  in
  (* CR bclement: it would be nice to handle fixed arity continuations here as
     well *)
  if not is_used
  then Delete
  else
    match get_unboxed_fields solution (Code_id_or_name.name name) with
    | Some fields -> Unbox fields
    | None -> Keep

let code_id_has_use (solution : _ Solution.t) code_id =
  (* code_ids from outside the analysis scope can have been used arbitrarily
     outside the scope *)
  has_use solution (Code_id_or_name.code_id code_id)
  || not (Analysis_scope.contains_code_id solution.analysis_scope code_id)

let field_used (solution : _ Solution.t) v f =
  match
    Code_id_or_name.Map.find_opt v solution.field_of_constructor_is_used
  with
  | None -> false
  | Some fields -> Field.Map.mem f fields

let find_answer map callee query =
  match Code_id_or_name.Map.find_opt callee map with
  | Some answer -> answer
  | None ->
    Misc.fatal_errorf "Analysis: no %s request for callee %a" query
      Code_id_or_name.print callee

let code_id_actually_directly_called (solution : _ Solution.t) closure
    ~original_params_arity ~original_result_arity =
  let code_ids =
    find_answer solution.directly_called
      (Code_id_or_name.name closure)
      "direct-call targets"
  in
  let is_possible code_id =
    let params_arity =
      Unboxing_analysis.get_original_params_arity solution.code_changes
        ~analysis_scope:solution.analysis_scope code_id
    in
    let result_arity =
      Unboxing_analysis.get_original_result_arity solution.code_changes
        ~analysis_scope:solution.analysis_scope code_id
    in
    Flambda_arity.equal_ignoring_subkinds original_params_arity params_arity
    && Flambda_arity.equal_ignoring_subkinds original_result_arity result_arity
  in
  Or_unknown.map code_ids ~f:(Code_id.Set.filter is_possible)

let rec apply_mask callee query mask arity =
  match arity, mask with
  | [], _ -> []
  | _ :: arity, keep :: mask -> keep :: apply_mask callee query mask arity
  | _ :: _, [] ->
    Misc.fatal_errorf "Analysis: insufficient %s argument width for callee %a"
      query Code_id_or_name.print callee

let never_returns (returns_with_source : PTA.returns_with_source) return_arity =
  match returns_with_source with
  | All_returns_have_source -> false
  | Returns_with_source returns_with_source ->
    (* CR ncourant: we should probably consider adding kinds to returns and
       params *)
    let num_returns = Flambda_arity.cardinal_unarized return_arity in
    let rec loop i =
      (* Test if at least one return has no source *)
      if i < 0
      then false
      else
        (not
           (Field.Map.mem (Field.normal_return_of_call i) returns_with_source))
        || loop (i - 1)
    in
    loop (num_returns - 1)

let arguments_used_by_known_arity_call (solution : _ Solution.t) callee
    ~params_arity ~return_arity =
  let mask, returns_with_source =
    find_answer solution.known_masks callee "known-arity"
  in
  ( apply_mask callee "known-arity" mask (Flambda_arity.unarize params_arity),
    ~never_returns:(never_returns returns_with_source return_arity) )

let arguments_used_by_unknown_arity_call (solution : _ Solution.t) callee
    ~params_arity ~return_arity =
  let masks = find_answer solution.unknown_masks callee "unknown-arity" in
  let rec apply_groups masks arity =
    match arity, masks with
    | [], _ ->
      Misc.fatal_errorf
        "arguments_used_by_known_arity_call: need at least one argument"
    | [arity], (mask, returns_with_source) :: _ ->
      ( apply_mask callee "unknown-arity" mask arity,
        ~never_returns:(never_returns returns_with_source return_arity) )
    | arity :: rest, (mask, _) :: masks ->
      let arguments_used, ~never_returns = apply_groups masks rest in
      ( apply_mask callee "unknown-arity" mask arity @ arguments_used,
        ~never_returns )
    | _ :: _, [] ->
      Misc.fatal_errorf
        "Analysis: insufficient unknown-arity argument groups for callee %a"
        Code_id_or_name.print callee
  in
  apply_groups masks (Flambda_arity.unarize_per_parameter params_arity)

let has_source (solution : _ Solution.t) v =
  Code_id_or_name.Map.mem v solution.has_source

let get_calling_convention_change (solution : _ Solution.t) ~params_arity
    code_id =
  Unboxing_analysis.get_calling_convention_change solution.code_changes
    ~analysis_scope:solution.analysis_scope ~params_arity code_id

let is_changing_calling_convention (solution : _ Solution.t) code_id =
  Unboxing_analysis.is_changing_calling_convention solution.code_changes
    ~analysis_scope:solution.analysis_scope code_id

let find_code_metadata (solution : _ Solution.t) code_id =
  Unboxing_analysis.find_code_metadata solution.code_changes
    ~analysis_scope:solution.analysis_scope code_id

let slot_offsets (solution : _ Solution.t) = solution.slot_offsets

let rewrite_kind_with_subkind (solution : _ Solution.t) =
  rewrite_kind_with_subkind solution.types_rewrite_context

let final_typing_env (solution : _ Solution.t) = solution.final_typing_env
