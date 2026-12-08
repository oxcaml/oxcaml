(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*                       Pierre Chambart, OCamlPro                        *)
(*           Mark Shinwell and Leo White, Jane Street Europe              *)
(*                                                                        *)
(*   Copyright 2013--2020 OCamlPro SAS                                    *)
(*   Copyright 2014--2020 Jane Street Group LLC                           *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open! Flambda.Import
module CSE = Common_subexpression_elimination
module K = Flambda_kind
module BP = Bound_parameter
module T = Flambda2_types
module TE = Flambda2_types.Typing_env
module LCS = Lifted_constant_state
module LC = Lifted_constant

type resolver =
  Compilation_unit.t -> Flambda2_types.Typing_env.Serializable.t option

type get_imported_code = unit -> Exported_code.t

module Disable_inlining_reason = struct
  type t =
    | Stub
    | Speculative_inlining

  let print ppf = function
    | Stub -> Format.fprintf ppf "Stub"
    | Speculative_inlining -> Format.fprintf ppf "Speculative_inlining"
end

module Disable_inlining = struct
  type t =
    | Disable_inlining of Disable_inlining_reason.t
    | Do_not_disable_inlining

  let print ppf = function
    | Disable_inlining reason ->
      Format.fprintf ppf "@[<hov 1>(Disable_inlining %a)@]"
        Disable_inlining_reason.print reason
    | Do_not_disable_inlining -> Format.fprintf ppf "Do_not_disable_inlining"
end

type t =
  { round : int;
    machine_width : Target_system.Machine_width.t;
    typing_env : TE.t;
    inlined_debuginfo : Inlined_debuginfo.t;
    fdo_copy_context : Inlined_debuginfo.t;
        (** The inlinings that copied the code being simplified: the functions
            of a set of closures met in an inlined body are copies. Their FDO
            counters are specialized with it as Simplify meets them (see
            [rewrite_fdo_counter]), so that they are not conflated with the
            original's or other copies'.

            This is separate from [inlined_debuginfo] because the copy is not
            itself inlined, so its debuginfo gets no inlined frames.

            [none] outside copies, and in inlined bodies, whose counters get the
            copy context of the call through the call site's counter (see
            [Fdo_counter.inline]), except for [fdo_unspecialized_copies]. *)
    fdo_unspecialized_copies : Inlined_debuginfo.t Code_id.Map.t;
        (** The copy contexts of the functions of the sets of closures being
            simplified, by their new code ids.

            Until they are simplified, those code ids are bound to the original
            code ([bind_existing_code_to_new_code_ids]), whose counters are not
            specialized yet. If that code is inlined in the meantime, its
            counters need the copy context of the set. *)
    disable_inlining : Disable_inlining.t;
    disable_partial_application_stub_generation : bool;
    inlined_attribute_to_forward :
      (Inlined_attribute.t * forwarded_from:Inlined_debuginfo.t) option;
    inlining_state : Inlining_state.t;
    propagating_float_consts : bool;
    at_unit_toplevel : bool;
    unit_toplevel_return_continuation : Continuation.t;
    unit_toplevel_exn_continuation : Continuation.t;
    unit_toplevel_alloc_region : Variable.t;
    variables_defined_at_toplevel : Variable.Set.t;
    cse : CSE.t;
    comparison_results : Comparison_result.t Variable.Map.t;
    are_rebuilding_terms : Are_rebuilding_terms.t;
    closure_info : Closure_info.t;
    get_imported_code : unit -> Exported_code.t;
    all_code : Code.t Code_id.Map.t;
    inlining_history_tracker : Inlining_history.Tracker.t;
    loopify_state : Loopify_state.t;
    replay_history : Replay_history.t;
        (* Replay history for the current continuation handler (or toplevel) *)
    specialization_cost : Specialization_cost.t;
    (* Accumulator to record whether the handler of the current continuation can
       be specialized, or whether there are reasons why it could not (or rather
       why it would not be beneficial) *)
    join_analysis : Apply_cont_rewrite_id.t Join_analysis.t option;
    (* Analysis from the latest join point. *)
    defined_variables_by_scope : Lifted_cont_params.t list;
        (* Stack of variables defined. The first element of the list refers to
           variables defined by the current continuation, and the last element
           of the list to variables that are defined at toplevel. We use the
           type [Lifted_cont_params.t] because the current only use of this
           field is the continuation lifting process. *)
    lifted : Variable.Set.t;
        (* This field provides a fast access to the set of parameters (as
           variables) added to the current continuation by the continuation
           lifting process. For these variables, it's important that we do not
           generate a fresh [Lifted_cont_param] when we execute
           [define_variable]. Note that this set will always be a subset of the
           head of the defined_variables_by_scope field. *)
    cost_of_lifting_continuations_out_of_current_one : int;
        (* This cost is the number of parameters that would have to be created
           if we lifted all continuations that are defined in the current
           continuation's handler. *)
    has_seen_a_non_liftable_continuation : bool;
        (* This flag is used to mark as non-liftable any continuation that is
           bound after a non-liftable continuation, since any continuation bound
           after a non-liftable continuation may refer to it.

           CR gbury: we may not need to do this if we had free_names on handlers
           that we have not explored yet. *)
    is_cold : bool;
        (* This flag is used to mark cold contexts, i.e. the body of cold
           functions and continuations. *)
    ppf_dump : Format.formatter
        (* This is used to dump intermediate representation via the mechanism in
           [Flambda_dump]. *)
  }

let print ppf
    { round;
      machine_width;
      typing_env;
      inlined_debuginfo;
      fdo_copy_context = _;
      fdo_unspecialized_copies = _;
      disable_inlining;
      disable_partial_application_stub_generation;
      inlined_attribute_to_forward;
      inlining_state;
      propagating_float_consts;
      at_unit_toplevel;
      unit_toplevel_exn_continuation;
      variables_defined_at_toplevel;
      cse;
      comparison_results;
      are_rebuilding_terms;
      closure_info;
      unit_toplevel_return_continuation;
      unit_toplevel_alloc_region;
      all_code;
      get_imported_code = _;
      inlining_history_tracker = _;
      loopify_state;
      replay_history;
      specialization_cost;
      defined_variables_by_scope;
      lifted = _;
      cost_of_lifting_continuations_out_of_current_one;
      has_seen_a_non_liftable_continuation;
      join_analysis;
      is_cold;
      ppf_dump = _
    } =
  let open! Misc.Sexp in
  print ppf
    [ d "round" round;
      a "machine_width" machine_width Target_system.Machine_width.print;
      a "typing_env" typing_env TE.print;
      a "inlined_debuginfo" inlined_debuginfo Inlined_debuginfo.print;
      a "disable_inlining" disable_inlining Disable_inlining.print;
      b "disable_partial_application_stub_generation"
        disable_partial_application_stub_generation;
      o "inlined_attribute_to_forward" inlined_attribute_to_forward
        (fun ppf (attribute, ~forwarded_from) ->
          Format.fprintf ppf "%a@ %a" Inlined_attribute.print attribute
            Inlined_debuginfo.print forwarded_from);
      a "inlining_state" inlining_state Inlining_state.print;
      b "propagating_float_consts" propagating_float_consts;
      b "at_unit_toplevel" at_unit_toplevel;
      a "unit_toplevel_return_continuation" unit_toplevel_return_continuation
        Continuation.print;
      a "unit_toplevel_exn_continuation" unit_toplevel_exn_continuation
        Continuation.print;
      a "unit_toplevel_alloc_region" unit_toplevel_alloc_region Variable.print;
      a "variables_defined_at_toplevel" variables_defined_at_toplevel
        Variable.Set.print;
      a "cse" cse CSE.print;
      a "comparison_results" comparison_results
        (Variable.Map.print Comparison_result.print);
      a "are_rebuilding_terms" are_rebuilding_terms Are_rebuilding_terms.print;
      a "closure_info" closure_info Closure_info.print;
      a "all_code" all_code (Code_id.Map.print Code.print);
      a "loopify_state" loopify_state Loopify_state.print;
      a "replay_history" replay_history Replay_history.print;
      a "specialization_cost" specialization_cost Specialization_cost.print;
      a "join_analysis" join_analysis
        (Format.pp_print_option Join_analysis.print ~none:(fun ppf () ->
             Format.fprintf ppf "()"));
      a "defined_variables_by_scope" defined_variables_by_scope
        (Format.pp_print_list ~pp_sep:Format.pp_print_space
           Lifted_cont_params.print);
      d "cost_of_lifting_continuations_out_of_current_one"
        cost_of_lifting_continuations_out_of_current_one;
      b "has_seen_a_non_liftable_continuation"
        has_seen_a_non_liftable_continuation;
      b "is_cold" is_cold ]

let define_continuations ~can_be_lifted t conts =
  let replay_history =
    Replay_history.define_continuations ~can_be_lifted conts t.replay_history
  in
  { t with replay_history }

let define_variable0 ~extra t var kind =
  let replay_history =
    if extra
    then t.replay_history
    else Replay_history.define_variable (Bound_var.var var) t.replay_history
  in
  let defined_variables_by_scope =
    if extra || Variable.Set.mem (Bound_var.var var) t.lifted
    then t.defined_variables_by_scope
    else
      match t.defined_variables_by_scope with
      | [] -> Misc.fatal_errorf "Empty stack of defined variables in denv."
      | variables_defined_in_current_continuation :: r ->
        let kind = Flambda_kind.With_subkind.anything kind in
        let variables_defined_in_current_continuation =
          Lifted_cont_params.new_param ~replay_history
            variables_defined_in_current_continuation
            (Bound_parameter.create (Bound_var.var var) kind
               (Bound_var.debug_uid var))
        in
        variables_defined_in_current_continuation :: r
  in
  let typing_env =
    let var = Bound_name.create_var var in
    TE.add_definition t.typing_env var kind
  in
  let variables_defined_at_toplevel =
    if t.at_unit_toplevel
    then Variable.Set.add (Bound_var.var var) t.variables_defined_at_toplevel
    else t.variables_defined_at_toplevel
  in
  { t with
    typing_env;
    replay_history;
    variables_defined_at_toplevel;
    defined_variables_by_scope
  }

let define_variable t var kind =
  (define_variable0 [@inlined hint]) ~extra:false t var kind

let define_extra_variable t var kind =
  (define_variable0 [@inlined hint]) ~extra:true t var kind

let create ~ppf_dump ~round ~machine_width ~(resolver : resolver)
    ~(get_imported_code : get_imported_code) ~propagating_float_consts
    ~unit_toplevel_exn_continuation ~unit_toplevel_return_continuation
    ~toplevel_my_alloc_region =
  let typing_env = TE.create ~machine_width ~resolver in
  { round;
    machine_width;
    typing_env;
    inlined_debuginfo = Inlined_debuginfo.none;
    fdo_copy_context = Inlined_debuginfo.none;
    fdo_unspecialized_copies = Code_id.Map.empty;
    disable_inlining = Do_not_disable_inlining;
    disable_partial_application_stub_generation = false;
    inlined_attribute_to_forward = None;
    inlining_state = Inlining_state.default ~round;
    propagating_float_consts;
    at_unit_toplevel = true;
    unit_toplevel_return_continuation;
    unit_toplevel_exn_continuation;
    unit_toplevel_alloc_region = toplevel_my_alloc_region;
    variables_defined_at_toplevel = Variable.Set.empty;
    cse = CSE.empty;
    comparison_results = Variable.Map.empty;
    are_rebuilding_terms = Are_rebuilding_terms.are_rebuilding;
    closure_info = Closure_info.not_in_a_closure;
    all_code = Code_id.Map.empty;
    get_imported_code;
    inlining_history_tracker =
      Inlining_history.Tracker.empty (Current_unit.get_cu_exn ());
    loopify_state = Loopify_state.do_not_loopify;
    replay_history = Replay_history.first_pass;
    specialization_cost = Specialization_cost.cannot_specialize At_toplevel;
    defined_variables_by_scope = [Lifted_cont_params.empty];
    lifted = Variable.Set.empty;
    cost_of_lifting_continuations_out_of_current_one = 0;
    has_seen_a_non_liftable_continuation = false;
    join_analysis = None;
    is_cold = false;
    ppf_dump
  }

let ppf_dump t = t.ppf_dump

let all_code t = t.all_code

let machine_width t = t.machine_width

let resolver t = TE.resolver t.typing_env

let typing_env t = t.typing_env

let round t = t.round

let get_continuation_scope t = TE.current_scope t.typing_env

let disable_inlining t = t.disable_inlining

let disable_partial_application_stub_generation t =
  t.disable_partial_application_stub_generation

let inlined_attribute_to_forward t = t.inlined_attribute_to_forward

let propagating_float_consts t = t.propagating_float_consts

let unit_toplevel_exn_continuation t = t.unit_toplevel_exn_continuation

let unit_toplevel_return_continuation t = t.unit_toplevel_return_continuation

let unit_toplevel_alloc_region t = t.unit_toplevel_alloc_region

let at_unit_toplevel t = t.at_unit_toplevel

let set_at_unit_toplevel_state t at_unit_toplevel = { t with at_unit_toplevel }

let is_defined_at_toplevel t var =
  Variable.Set.mem var t.variables_defined_at_toplevel

let defined_variables_by_scope t = t.defined_variables_by_scope

let get_inlining_state t = t.inlining_state

let set_inlining_state t inlining_state = { t with inlining_state }

let inlining_history_tracker t = t.inlining_history_tracker

let relative_history t =
  Inlining_history.Tracker.relative t.inlining_history_tracker

let set_inlining_history_tracker inlining_history_tracker t =
  { t with inlining_history_tracker }

let increment_continuation_scope t =
  { t with typing_env = TE.increment_scope t.typing_env }

let bump_current_level_scope t =
  { t with typing_env = TE.bump_current_level_scope t.typing_env }

let enter_stub_function t =
  { t with
    disable_inlining = Disable_inlining Stub;
    disable_partial_application_stub_generation =
      Flambda_features.simplify_stubs ()
      || t.disable_partial_application_stub_generation
  }

let enter_set_of_closures
    { machine_width;
      round;
      typing_env;
      inlined_debuginfo;
      fdo_copy_context;
      fdo_unspecialized_copies;
      disable_inlining;
      disable_partial_application_stub_generation;
      inlined_attribute_to_forward = _;
      inlining_state;
      propagating_float_consts;
      at_unit_toplevel = _;
      unit_toplevel_return_continuation;
      unit_toplevel_exn_continuation;
      unit_toplevel_alloc_region;
      variables_defined_at_toplevel;
      cse = _;
      comparison_results = _;
      are_rebuilding_terms;
      closure_info = _;
      get_imported_code;
      all_code;
      inlining_history_tracker;
      loopify_state = _;
      replay_history = _;
      specialization_cost = _;
      defined_variables_by_scope = _;
      lifted = _;
      cost_of_lifting_continuations_out_of_current_one = _;
      has_seen_a_non_liftable_continuation = _;
      join_analysis = _;
      is_cold = _;
      ppf_dump
    } =
  { machine_width;
    round;
    typing_env = TE.closure_env typing_env;
    inlined_debuginfo = Inlined_debuginfo.none;
    fdo_copy_context =
      (* The functions of a set met in an inlined body are copies. *)
      (if Inlined_debuginfo.is_none inlined_debuginfo
       then fdo_copy_context
       else inlined_debuginfo);
    fdo_unspecialized_copies;
    disable_inlining;
    disable_partial_application_stub_generation;
    inlined_attribute_to_forward = None;
    inlining_state;
    propagating_float_consts;
    at_unit_toplevel = false;
    unit_toplevel_return_continuation;
    unit_toplevel_exn_continuation;
    unit_toplevel_alloc_region;
    variables_defined_at_toplevel;
    cse = CSE.empty;
    comparison_results = Variable.Map.empty;
    are_rebuilding_terms;
    closure_info = Closure_info.in_a_set_of_closures;
    get_imported_code;
    all_code;
    inlining_history_tracker;
    loopify_state = Loopify_state.do_not_loopify;
    replay_history = Replay_history.first_pass;
    specialization_cost = Specialization_cost.cannot_specialize At_toplevel;
    join_analysis = None;
    defined_variables_by_scope = [Lifted_cont_params.empty];
    lifted = Variable.Set.empty;
    cost_of_lifting_continuations_out_of_current_one = 0;
    has_seen_a_non_liftable_continuation = false;
    is_cold = false;
    ppf_dump
  }

let define_symbol t sym kind =
  let typing_env =
    let sym = Bound_name.create (Name.symbol sym) Name_mode.normal in
    TE.add_definition t.typing_env sym kind
  in
  { t with typing_env }

let define_name t name kind =
  Name.pattern_match (Bound_name.name name)
    ~var:(fun[@inline] var ->
      (define_variable [@inlined hint]) t
        (Bound_var.create var Flambda_debug_uid.none
           (* CR sspies: In the future, improve the debug UID propagation
              here. *)
           (Bound_name.name_mode name))
        kind)
    ~symbol:(fun[@inline] sym -> (define_symbol [@inlined hint]) t sym kind)

let add_variable0 ~extra t var ty =
  let t = (define_variable0 [@inlined hint]) ~extra t var (T.kind ty) in
  { t with
    typing_env = TE.add_equation t.typing_env (Name.var (Bound_var.var var)) ty
  }

let add_variable t var ty =
  (add_variable0 [@inlined hint]) ~extra:false t var ty

let add_symbol t sym ty =
  let t = (define_symbol [@inlined hint]) t sym (T.kind ty) in
  { t with typing_env = TE.add_equation t.typing_env (Name.symbol sym) ty }

let add_name t name ty =
  Name.pattern_match (Bound_name.name name)
    ~var:(fun[@inline] var ->
      add_variable t
        (Bound_var.create var Flambda_debug_uid.none
           (* CR sspies: In the future, improve the debug UID propagation
              here. *)
           (Bound_name.name_mode name))
        ty)
    ~symbol:(fun[@inline] sym -> add_symbol t sym ty)

let add_equation_on_variable t var ty =
  let typing_env = TE.add_equation t.typing_env (Name.var var) ty in
  { t with typing_env }

let mem_name t name = TE.mem t.typing_env name

let mem_variable t var = TE.mem t.typing_env (Name.var var)

let add_equation_on_symbol t sym ty =
  let typing_env =
    let sym = Name.symbol sym in
    TE.add_equation t.typing_env sym ty
  in
  { t with typing_env }

let mem_symbol t sym = mem_name t (Name.symbol sym)

let find_symbol t sym = TE.find (typing_env t) (Name.symbol sym) (Some K.value)

let add_symbol_projection t var proj =
  { t with typing_env = TE.add_symbol_projection t.typing_env var proj }

let find_symbol_projection t var = TE.find_symbol_projection t.typing_env var

let define_name_if_undefined t name kind =
  if TE.mem t.typing_env (Bound_name.name name)
  then t
  else define_name t name kind

let add_equation_on_name t name ty =
  let typing_env = TE.add_equation t.typing_env name ty in
  { t with typing_env }

let define_parameters ~extra t ~params =
  List.fold_left
    (fun t param ->
      let param_var, param_duid = BP.var_and_uid param in
      let var = Bound_var.create param_var param_duid Name_mode.normal in
      define_variable0 ~extra t var (K.With_subkind.kind (BP.kind param)))
    t
    (Bound_parameters.to_list params)

let add_parameters ~extra ?(name_mode = Name_mode.normal) t params ~param_types
    =
  let params' = params in
  let params = Bound_parameters.to_list params in
  if List.compare_lengths params param_types <> 0
  then
    Misc.fatal_errorf
      "Mismatch between number of [params] and [param_types]:@ (%a)@ and@ %a"
      Bound_parameters.print params'
      (Format.pp_print_list ~pp_sep:Format.pp_print_space T.print)
      param_types;
  List.fold_left2
    (fun t param param_type ->
      let param_var, param_duid = BP.var_and_uid param in
      let var = Bound_var.create param_var param_duid name_mode in
      add_variable0 ~extra t var param_type)
    t params param_types

let add_parameters_with_unknown_types ~extra ?alloc_modes ?name_mode t params =
  let params' = params in
  let params = Bound_parameters.to_list params in
  let alloc_modes =
    match alloc_modes with
    | Some alloc_modes ->
      if List.compare_lengths alloc_modes params <> 0
      then
        Misc.fatal_errorf "Params and alloc modes do not match up:@ %a"
          Bound_parameters.print params';
      alloc_modes
    | None -> List.map (fun _ -> Alloc_mode.For_types.unknown ()) params
  in
  let param_types =
    ListLabels.map2 params alloc_modes ~f:(fun param alloc_mode ->
        T.unknown_with_subkind ~alloc_mode (BP.kind param)
          ~machine_width:t.machine_width)
  in
  add_parameters ~extra ?name_mode t params' ~param_types

let mark_parameters_as_toplevel t params =
  let variables_defined_at_toplevel =
    Variable.Set.union t.variables_defined_at_toplevel
      (Bound_parameters.var_set params)
  in
  { t with variables_defined_at_toplevel }

let extend_typing_environment t env_extension =
  (* There doesn't seem any need to augment [t.variables_defined_at_toplevel]
     here for the existential variables, since they will have [In_types]
     mode. *)
  let typing_env =
    TE.add_env_extension_with_extra_variables t.typing_env env_extension
  in
  { t with typing_env }

let with_typing_env t typing_env = { t with typing_env }

let map_typing_env t ~f = with_typing_env t (f t.typing_env)

let check_name_is_bound t name =
  if not (TE.mem t.typing_env name)
  then
    Misc.fatal_errorf "Unbound name %a in environment:@ %a" Name.print name
      print t

let check_simple_is_bound t (simple : Simple.t) =
  Simple.pattern_match simple
    ~name:(fun name ~coercion:_ -> check_name_is_bound t name)
    ~const:(fun _ -> ())

let mem_code t id =
  Code_id.Map.mem id t.all_code || Exported_code.mem id (t.get_imported_code ())

let find_code_metadata_exn t id =
  match Code_id.Map.find id t.all_code with
  | code -> Code.code_metadata code
  | exception Not_found -> (
    (* We don't care which unit the metadata is coming from, so if we have
       already loaded the metadata in imported code, return it. *)
    match Exported_code.find_exn (t.get_imported_code ()) id with
    | code_or_metadata -> Code_or_metadata.code_metadata code_or_metadata
    | exception Not_found ->
      (* Sometimes the metadata is not properly reexported; try to force loading
         it. *)
      let (_ : TE.Serializable.t option) =
        TE.resolver t.typing_env (Code_id.get_compilation_unit id)
      in
      Code_or_metadata.code_metadata
        (Exported_code.find_exn (t.get_imported_code ()) id))

let find_code_exn t id =
  match Code_id.Map.find_or_null id t.all_code with
  | This code -> Code_or_metadata.create code
  | Null ->
    (* We might have already loaded the metadata, from another unit that
       references it. However we force loading of the corresponding .cmx to make
       sure that we will have access to the actual code (assuming the .cmx isn't
       missing). *)
    let (_ : TE.Serializable.t option) =
      TE.resolver t.typing_env (Code_id.get_compilation_unit id)
    in
    Exported_code.find_exn (t.get_imported_code ()) id

let define_code t ~code_id ~code =
  if not (Code_id.in_compilation_unit code_id (Current_unit.get_cu_exn ()))
  then
    Misc.fatal_errorf "Cannot define code ID %a as it is from another unit:@ %a"
      Code_id.print code_id Code.print code;
  if not (Code_id.equal code_id (Code.code_id code))
  then
    Misc.fatal_errorf "Code ID %a does not match code ID in@ %a" Code_id.print
      code_id Code.print code;
  let typing_env =
    TE.add_to_code_age_relation t.typing_env ~new_code_id:code_id
      ~old_code_id:(Code.newer_version_of code)
  in
  let all_code = Code_id.Map.add code_id code t.all_code in
  { t with typing_env; all_code }

let cse t = t.cse

let comparison_results t = t.comparison_results

let add_cse t prim ~bound_to ~name_mode =
  if not (Name_mode.is_normal name_mode)
  then t
  else
    let scope = get_continuation_scope t in
    let cse = CSE.add t.cse prim ~bound_to scope in
    let comparison_results =
      let prim = Flambda_primitive.Eligible_for_cse.to_primitive prim in
      match
        ( Comparison_result.create ~prim ~comparison_results:t.comparison_results,
          Simple.must_be_var bound_to )
      with
      | None, _ | _, None -> t.comparison_results
      | Some comp, Some (var, _) ->
        Variable.Map.add var comp t.comparison_results
    in
    { t with cse; comparison_results }

let find_cse t prim = CSE.find t.cse prim

let find_comparison_result t var =
  Variable.Map.find_opt var t.comparison_results

let with_cse t cse = { t with cse }

let set_do_not_rebuild_terms_and_disable_inlining t disable_inlining_reason =
  { t with
    are_rebuilding_terms = Are_rebuilding_terms.are_not_rebuilding;
    disable_inlining = Disable_inlining disable_inlining_reason
  }

let set_disable_inlining t reason =
  { t with disable_inlining = Disable_inlining reason }

let set_rebuild_terms t =
  { t with are_rebuilding_terms = Are_rebuilding_terms.are_rebuilding }

let are_rebuilding_terms t = t.are_rebuilding_terms

let enter_closure code_id ~return_continuation ~exn_continuation ~my_closure
    ~my_alloc_region t =
  { t with
    closure_info =
      Closure_info.in_a_closure code_id ~return_continuation ~exn_continuation
        ~my_closure ~my_alloc_region
  }

let closure_info t = t.closure_info

let inlining_arguments { inlining_state; _ } =
  Inlining_state.arguments inlining_state

let set_inlining_arguments arguments t =
  { t with
    inlining_state = Inlining_state.with_arguments arguments t.inlining_state
  }

(* CR mshinwell/gbury: we might be dropping [Enter_inlined_apply] context here
   when mixing code compiled in classic and Simplify modes *)

let set_inlined_debuginfo t ~from =
  { t with
    inlined_debuginfo = from.inlined_debuginfo;
    fdo_copy_context = from.fdo_copy_context;
    fdo_unspecialized_copies = from.fdo_unspecialized_copies
  }

let clear_inlined_debuginfo t =
  { t with inlined_debuginfo = Inlined_debuginfo.none }

let clear_fdo_copy_context t =
  { t with fdo_copy_context = Inlined_debuginfo.none }

let inlined_attribute_to_forward_through_inlined_apply t ~from_apply_expr
    ~inlined_attribute =
  match (inlined_attribute : Inlined_attribute.t) with
  | Forward_inlined ->
    Option.map
      (fun (inlined, ~forwarded_from) ->
        ( inlined,
          ~forwarded_from:(Inlined_debuginfo.merge forwarded_from
                             ~from_apply_expr) ))
      t.inlined_attribute_to_forward
  | ( Always_inlined _ | Hint_inlined | Never_inlined | Unroll _
    | Default_inlined ) as inlined ->
    Some (inlined, ~forwarded_from:from_apply_expr)

let merge_inlined_debuginfo_and_forward_inlined_attribute t ~from_apply_expr
    ~inlined_attribute =
  let inlined_attribute_to_forward =
    inlined_attribute_to_forward_through_inlined_apply t ~from_apply_expr
      ~inlined_attribute
  in
  { t with
    inlined_attribute_to_forward;
    inlined_debuginfo =
      Inlined_debuginfo.merge t.inlined_debuginfo ~from_apply_expr
  }

let add_inlined_debuginfo t dbg =
  Inlined_debuginfo.rewrite t.inlined_debuginfo dbg

let rewrite_fdo_counter t counter =
  Inlined_debuginfo.inline_fdo_counter t.inlined_debuginfo
    (Inlined_debuginfo.specialize_fdo_counter t.fdo_copy_context counter)

let rewrite_fdo_annotation t annotation =
  Fdo_annotation.map (rewrite_fdo_counter t) annotation

let add_fdo_unspecialized_copy t code_id =
  if
    Flambda_features.fdo_counters ()
    && not (Inlined_debuginfo.is_none t.fdo_copy_context)
  then
    { t with
      fdo_unspecialized_copies =
        Code_id.Map.add code_id t.fdo_copy_context t.fdo_unspecialized_copies
    }
  else t

let fdo_stub_callsite_counter t =
  Inlined_debuginfo.stub_callsite_counter t.inlined_debuginfo

let enter_inlined_apply ~called_code ~apply ~was_inline_always t =
  let arguments =
    let arguments = Inlining_state.arguments t.inlining_state in
    (* CR ncourant: why do we combine with [called_code]'s inlining arguments,
       when we don't do that for regular apply_exprs? *)
    let arguments =
      Inlining_arguments.combine ~from_env:arguments
        ~from_metadata:(Code.inlining_arguments called_code)
    in
    Inlining_arguments.combine ~from_env:arguments
      ~from_metadata:(Apply.inlining_arguments apply)
  in
  let inlining_state =
    (* The depth limit for [@inline always] and [@inlined always] is really to
       make sure the compiler terminates if user code containing implicit
       recursion turns into explicit recursion within Flambda. We want to honour
       the user's requests for these attributes basically all the time. As such
       inlining when these attributes are in effect affects the depth limit much
       less than in other scenarios. *)
    let is_stub = Code.stub called_code in
    let increment =
      if is_stub
      then 0
      else if was_inline_always
      then 1
      else Flambda_features.Inlining.depth_scaling_factor
    in
    Inlining_state.with_arguments arguments
      (Inlining_state.increment_depth t.inlining_state ~is_stub ~by:increment)
  in
  let called_code_is_stub = Code.stub called_code in
  if
    called_code_is_stub
    && Flambda_features.fdo_counters ()
    && Flambda_features.check_invariants ()
  then Fdo_term_counters.check_stub_calls called_code;
  let inlined_debuginfo =
    Inlined_debuginfo.create ~called_code_id:(Code.code_id called_code)
      ~called_code_is_stub ~apply_dbg:(Apply.dbg apply)
      ~apply_callsite_counter:(Apply.callsite_counter apply)
  in
  let inlined_attribute_to_forward =
    inlined_attribute_to_forward_through_inlined_apply t
      ~from_apply_expr:inlined_debuginfo
      ~inlined_attribute:(Apply.inlined apply)
  in
  { t with
    inlined_debuginfo;
    fdo_copy_context =
      (* The counters of [called_code] are already specialized (if needed), and
         the call site's counter carries the copy context of the function the
         call is in, except for an unspecialized copy. *)
      Option.value
        (Code_id.Map.find_opt (Code.code_id called_code)
           t.fdo_unspecialized_copies)
        ~default:Inlined_debuginfo.none;
    inlined_attribute_to_forward;
    inlining_state;
    inlining_history_tracker =
      Inlining_history.Tracker.enter_inlined_apply
        ~callee:(Code.absolute_history called_code)
        ~dbg:(Apply.dbg apply)
        ~apply_relative_history:(Apply.relative_history apply)
        t.inlining_history_tracker
  }

let generate_phantom_lets t =
  Flambda_features.debug ()
  && Flambda_features.Expert.phantom_lets ()
  (* It would be a waste of time generating phantom lets when not rebuilding
     terms, since they have no effect on cost metrics. *)
  && Are_rebuilding_terms.do_rebuild_terms (are_rebuilding_terms t)

let loopify_state t = t.loopify_state

let set_loopify_state loopify_state t = { t with loopify_state }

let with_code_age_relation code_age_relation t =
  { t with
    typing_env = TE.with_code_age_relation t.typing_env code_age_relation
  }

let with_join_analysis join_analysis t = { t with join_analysis }

let join_analysis t = t.join_analysis

let with_replay_history replay t =
  (* CR gbury: should we try and have a "dummy" replay history for the temporary
     envs created during join points ? *)
  let replay_history =
    match replay with
    | None -> Replay_history.first_pass
    | Some (previous_history, always_inline) ->
      Replay_history.replay ~always_inline previous_history
  in
  { t with replay_history }

let enter_continuation_handler lifted_params t =
  let lifted =
    Lifted_cont_params.fold ~init:Variable.Set.empty
      ~f:(fun bp set -> Variable.Set.add (Bound_parameter.var bp) set)
      lifted_params
  in
  { t with
    lifted;
    defined_variables_by_scope = lifted_params :: t.defined_variables_by_scope;
    cost_of_lifting_continuations_out_of_current_one = 0;
    (* we only do shallow lifting : thus the question of whether a continuation
       k' can be lifted out of the handler of a continuation k, does not depend
       on whether k has been lifted or not (or was liftable or not). Therefore
       we reset the `has_seen_a_non_liftable_continuation` when we enter a new
       continuation handler *)
    has_seen_a_non_liftable_continuation = false;
    specialization_cost = Specialization_cost.can_specialize ()
  }

let add_lifted_constant_state ?maybe_already_defined denv lifted =
  let initial_denv = denv in
  let maybe_already_defined =
    match maybe_already_defined with None -> false | Some () -> true
  in
  let denv =
    LCS.fold lifted ~init:denv ~f:(fun denv lifted_constant ->
        let types_of_symbols = LC.types_of_symbols lifted_constant in
        Symbol.Map.fold
          (fun sym (_denv, typ) denv ->
            if maybe_already_defined && mem_symbol denv sym
            then denv
            else define_symbol denv sym (T.kind typ))
          types_of_symbols denv)
  in
  let typing_env =
    let typing_env = typing_env denv in
    LCS.fold lifted ~init:typing_env ~f:(fun typing_env lifted_constant ->
        let types_of_symbols = LC.types_of_symbols lifted_constant in
        Symbol.Map.fold
          (fun sym (typing_env_at_definition, typ) typing_env ->
            if maybe_already_defined && mem_symbol initial_denv sym
            then typing_env
            else
              let sym = Name.symbol sym in
              let env_extension =
                (* CR mshinwell: Maybe sometimes this could be done at a time
                   previous to this point. *)
                (* CR pchambart: Maybe some of these make_suitable calls could
                   be combined into one *)
                T.make_suitable_for_environment typing_env_at_definition
                  (Everything_not_in typing_env)
                  [sym, typ]
              in
              TE.add_env_extension_with_extra_variables typing_env env_extension)
          types_of_symbols typing_env)
  in
  LCS.fold lifted ~init:(with_typing_env denv typing_env)
    ~f:(fun denv lifted_constant ->
      let pieces_of_code =
        LC.defining_exprs lifted_constant
        |> Rebuilt_static_const.Group.pieces_of_code_including_those_not_rebuilt
      in
      Code_id.Map.fold
        (fun code_id code denv ->
          if maybe_already_defined && mem_code denv code_id
          then denv
          else define_code denv ~code_id ~code)
        pieces_of_code denv)

let variables_defined_in_current_continuation t =
  match t.defined_variables_by_scope with
  | [] -> Misc.fatal_errorf "Empty stack of defined_variables_by_scope in denv"
  | res :: _ -> res

let cost_of_lifting_continuations_out_of_current_one t =
  t.cost_of_lifting_continuations_out_of_current_one

let add_lifting_cost cost t =
  if cost < 0
  then Misc.fatal_errorf "Negative cost of lifting continuation"
  else
    { t with
      cost_of_lifting_continuations_out_of_current_one =
        t.cost_of_lifting_continuations_out_of_current_one + cost
    }

let has_seen_a_non_liftable_continuation t =
  t.has_seen_a_non_liftable_continuation

let set_has_seen_a_non_liftable_continuation t =
  if t.has_seen_a_non_liftable_continuation
  then t
  else { t with has_seen_a_non_liftable_continuation = true }

let is_cold t = t.is_cold

let mark_as_cold t = if t.is_cold then t else { t with is_cold = true }

let must_inline t = Replay_history.must_inline t.replay_history

let replay_history t = t.replay_history

let record_inlining_decision ~apply decision t =
  { t with
    replay_history =
      Replay_history.record_inlining_decision ~apply decision t.replay_history
  }

let map_specialization_cost ~f t =
  let specialization_cost = f t.specialization_cost in
  { t with specialization_cost }

let specialization_cost t = t.specialization_cost

let denv_for_lifted_continuation ~denv_for_join ~denv =
  (* At this point, we are lifting a continuation k' with handler [handler], out
     of a continuation k, and:

     - [denv_for_join] is the denv just before the let_cont for k

     - [denv] is the denv just before the let_cont for k'

     And we need to decide which parts of denv to use to simplify the handler of
     k' after they are lifted out from the handler of k. *)
  { (* denv *)
    machine_width = denv.machine_width;
    inlined_debuginfo = denv.inlined_debuginfo;
    fdo_copy_context = denv.fdo_copy_context;
    fdo_unspecialized_copies = denv.fdo_unspecialized_copies;
    disable_inlining = denv.disable_inlining;
    disable_partial_application_stub_generation =
      denv.disable_partial_application_stub_generation;
    inlined_attribute_to_forward = denv.inlined_attribute_to_forward;
    inlining_state = denv.inlining_state;
    inlining_history_tracker = denv.inlining_history_tracker;
    (* denv_for_join *)
    all_code = denv_for_join.all_code;
    typing_env = denv_for_join.typing_env;
    at_unit_toplevel = denv_for_join.at_unit_toplevel;
    variables_defined_at_toplevel = denv_for_join.variables_defined_at_toplevel;
    cse = denv_for_join.cse;
    comparison_results = denv_for_join.comparison_results;
    replay_history = denv_for_join.replay_history;
    specialization_cost = denv_for_join.specialization_cost;
    join_analysis = denv_for_join.join_analysis;
    defined_variables_by_scope = denv_for_join.defined_variables_by_scope;
    lifted = denv_for_join.lifted;
    cost_of_lifting_continuations_out_of_current_one =
      denv_for_join.cost_of_lifting_continuations_out_of_current_one;
    has_seen_a_non_liftable_continuation =
      denv_for_join.has_seen_a_non_liftable_continuation;
    is_cold = denv_for_join.is_cold;
    (* For the following fields, both denvs should have the same value of these
       fields *)
    round = denv.round;
    propagating_float_consts = denv.propagating_float_consts;
    unit_toplevel_return_continuation = denv.unit_toplevel_return_continuation;
    unit_toplevel_exn_continuation = denv.unit_toplevel_exn_continuation;
    unit_toplevel_alloc_region = denv.unit_toplevel_alloc_region;
    are_rebuilding_terms = denv.are_rebuilding_terms;
    closure_info = denv.closure_info;
    get_imported_code = denv.get_imported_code;
    loopify_state = denv.loopify_state;
    ppf_dump = denv.ppf_dump
  }
