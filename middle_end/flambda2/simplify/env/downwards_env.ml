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

type resolver = Compilation_unit.t -> Flambda2_types.Serializable_env.t option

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

(* Continuation lifting involves two different kinds of information.

   The lifting analysis is about the current continuation handler: it records
   the cost of lifting continuations out of it, should the decision to do so be
   made. It is reset when entering a continuation handler.

   The lifted continuations are the liftings that have already been decided, for
   the continuations in scope: their uses must pass the arguments for their
   lifted params. They are not reset when entering a continuation handler, since
   lifted continuations can be used from the handlers of other continuations. *)

type lifting_analysis =
  { num_variables_defined : int;
        (* Number of variables defined so far by the current continuation
           handler (including its parameters): the number of parameters that
           would have to be added to a let cont lifted out of it. *)
    cost_of_lifting : int
        (* The number of parameters that would have to be created if all the let
           conts seen so far in the current continuation's handler were lifted
           out of it. *)
  }

type lifted_continuations =
  { continuations :
      (Lifted_free_var.t list * is_exn_handler:bool) Continuation.Map.t;
        (* The continuations that have been lifted (out of a continuation being
           specialized), with their free variables, and whether they are
           exception handlers. *)
    free_var_args : Simple.t Variable.Map.t
        (* For each free variable of the lifted continuations, the argument that
           stands for it in the current scope, or a variable that is itself a
           free variable (see [lifted_free_var_arg]). *)
  }

(* The "source context" is the part of the environment that depends on the
   location of the code being simplified in the original term.

   When a piece of code is moved into a different context (such as when inlining
   or lifting a continuation), this contains the information that must be taken
   from the original context of the code (e.g. for inlining, the information
   must be taken from the context of the [apply_cont]; for lifting, it must be
   taken from the context of the [let cont] prior to being lifted). *)
type source_context =
  { delayed_rewrites : delayed_rewrites;
    disable_inlining : Disable_inlining.t;
    disable_partial_application_stub_generation : bool;
    inlining_state : Inlining_state.t;
    inlining_history_tracker : Inlining_history.Tracker.t;
    fdo_unspecialized_copies : Fdo_counter.t Code_id.Map.t
        (* Counters in specialized code get rewritten while they get simplified.
           These copies might themselves get inlined during simplification. This
           field allows us to look up what rewriting is to be done for such
           counters. *)
  }

(* The "delayed rewrites" contain the part of the source context that apply
   "lazy" rewriting to the term as it is being processed. This is the part of
   the source environment that needs to be reset when re-simplifying a partially
   rebuilt term, as those rewrites have already been applied. *)
and delayed_rewrites =
  { inlined_attribute_to_forward :
      (Inlined_attribute.t * forwarded_from:Inlined_debuginfo.t) option;
    inlined_debuginfo : Inlined_debuginfo.t;
    fdo_inlined_at : Fdo_counter.t option;
        (* While simplifying an inlined body, this is the FDO counter of the
           inlined call. Counters in an inlined body get this appended to their
           inlining context. We assume at most one inlining is in effect (since
           we don't support classic mode.) *)
    fdo_copied_at : Fdo_counter.t option;
        (* FDO needs to rename the counters of specialized code due to inlining.
           This field is the counter of the inlined call that led to said
           specialisation. Note that this is separate from [fdo_inlined_at]
           above because the copy is not itself inlined. *)
    lifted_continuations : lifted_continuations
  }

(* The "unit info" is the part of the environment that is shared by all code in
   a given compilation unit. This should be constant within a single
   simplification pass. *)
type unit_info =
  { round : int;
    machine_width : Target_system.Machine_width.t;
    propagating_float_consts : bool;
    unit_toplevel_return_continuation : Continuation.t;
    unit_toplevel_exn_continuation : Continuation.t;
    unit_toplevel_alloc_region : Variable.t;
    get_imported_code : unit -> Exported_code.t;
    ppf_dump : Format.formatter
        (* This is used to dump intermediate representation via the mechanism in
           [Flambda_dump]. *)
  }

type continuation_context =
  { specialization_cost : Specialization_cost.t;
    (* Accumulator to record whether the handler of the current continuation can
       be specialized, or whether there are reasons why it could not (or rather
       why it would not be beneficial) *)
    join_analysis : Apply_cont_rewrite_id.t Join_analysis.t option;
    (* Analysis since the start of this continuation. *)
    lifting_analysis : lifting_analysis
  }

type runtime_context =
  { at_unit_toplevel : bool;
    is_cold : bool
        (* This flag is used to mark cold contexts, i.e. the body of cold
           functions and continuations. *)
  }

(* The environment is split into separate sections depending on how they get
   propagated during the traversal (we use [_info] when the information is
   frozen, and [_context] when it can be updated as we explore the term).

   The difference between the [continuation_context], [source_context], and
   [runtime_context] is in how they are propagated when entering a continuation
   handler and when moving code around (e.g. inlining and lifting).

   Inside a continuation handler:

   - The [source_context] before the [let cont] is preserved;

   - The [continuation_context] is reset;

   - The [runtime_context] is combined from that of the [let cont] and of the
   continuation uses;

   - All other fields from the [let cont] environment are valid, but might (if
   join points are enabled) be refined from the continuation uses.

   When moving code (continuation inlining, continuation lifting):

   - The [source_context] of the original location is preserved;

   - The [runtime_context] is combined from that of the origin and destination.

   - All other fields are taken from the destination environment. *)
type t =
  { unit_info : unit_info;
        (** Information shared with all code in the current compilation unit. *)
    closure_info : Closure_info.t;
        (** Information shared with all code in the current closure. *)
    continuation_context : continuation_context;
        (** Information related to the current continuation.

            Reset when entering a continuation handler. *)
    source_context : source_context;
        (** Information related to the position in the source term (e.g.
            information related to inlining and continuation lifting).

            The [source_context] inside a continuation handler is the same as
            the [source_context] of the [let cont], and when moving code, the
            [source_context] is that of the original location of the code. *)
    runtime_context : runtime_context;
        (** Approximations about how often the code is expected to run. *)
    typing_env : TE.t;
    variables_defined_at_toplevel : Variable.Set.t;
    cse : CSE.t;
    comparison_results : Comparison_result.t Variable.Map.t;
    are_rebuilding_terms : Are_rebuilding_terms.t;
    all_code : Code.t Code_id.Map.t
  }

let empty_lifting_analysis = { num_variables_defined = 0; cost_of_lifting = 0 }

let no_lifted_continuations =
  { continuations = Continuation.Map.empty; free_var_args = Variable.Map.empty }

let no_delayed_rewrites =
  { inlined_debuginfo = Inlined_debuginfo.none;
    fdo_inlined_at = None;
    fdo_copied_at = None;
    lifted_continuations = no_lifted_continuations;
    inlined_attribute_to_forward = None
  }

let print ppf
    { unit_info =
        { round;
          machine_width;
          propagating_float_consts;
          unit_toplevel_return_continuation;
          unit_toplevel_exn_continuation;
          unit_toplevel_alloc_region;
          get_imported_code = _;
          ppf_dump = _
        };
      closure_info;
      source_context =
        { delayed_rewrites =
            { inlined_debuginfo;
              fdo_inlined_at = _;
              fdo_copied_at = _;
              inlined_attribute_to_forward;
              lifted_continuations = _
            };
          disable_inlining;
          disable_partial_application_stub_generation;
          inlining_state;
          inlining_history_tracker = _;
          fdo_unspecialized_copies = _
        };
      continuation_context =
        { specialization_cost;
          lifting_analysis = { num_variables_defined; cost_of_lifting };
          join_analysis
        };
      runtime_context = { at_unit_toplevel; is_cold };
      typing_env;
      variables_defined_at_toplevel;
      cse;
      comparison_results;
      are_rebuilding_terms;
      all_code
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
      a "specialization_cost" specialization_cost Specialization_cost.print;
      a "join_analysis" join_analysis
        (Format.pp_print_option Join_analysis.print ~none:(fun ppf () ->
             Format.fprintf ppf "()"));
      d "variables_defined_in_current_continuation" num_variables_defined;
      d "cost_of_lifting_continuations_out_of_current_one" cost_of_lifting;
      b "is_cold" is_cold ]

let define_variable0 ~extra t var kind =
  let continuation_context =
    (* Extra params, and variables that cannot be used in normal mode, are never
       free variables of lifted continuations (see [Simplify_let_cont_expr]). *)
    if extra || not (Name_mode.is_normal (Bound_var.name_mode var))
    then t.continuation_context
    else
      { t.continuation_context with
        lifting_analysis =
          { t.continuation_context.lifting_analysis with
            num_variables_defined =
              t.continuation_context.lifting_analysis.num_variables_defined + 1
          }
      }
  in
  let typing_env =
    let var = Bound_name.create_var var in
    TE.add_definition t.typing_env var kind
  in
  let variables_defined_at_toplevel =
    if t.runtime_context.at_unit_toplevel
    then Variable.Set.add (Bound_var.var var) t.variables_defined_at_toplevel
    else t.variables_defined_at_toplevel
  in
  { t with typing_env; variables_defined_at_toplevel; continuation_context }

let define_variable t var kind =
  (define_variable0 [@inlined hint]) ~extra:false t var kind

let define_extra_variable t var kind =
  (define_variable0 [@inlined hint]) ~extra:true t var kind

let create ~ppf_dump ~round ~machine_width ~(resolver : resolver)
    ~(get_imported_code : get_imported_code) ~propagating_float_consts
    ~unit_toplevel_exn_continuation ~unit_toplevel_return_continuation
    ~toplevel_my_alloc_region =
  let unit_info =
    { round;
      machine_width;
      propagating_float_consts;
      unit_toplevel_return_continuation;
      unit_toplevel_alloc_region = toplevel_my_alloc_region;
      unit_toplevel_exn_continuation;
      get_imported_code;
      ppf_dump
    }
  in
  let source_context =
    { delayed_rewrites =
        { inlined_debuginfo = Inlined_debuginfo.none;
          fdo_inlined_at = None;
          fdo_copied_at = None;
          inlined_attribute_to_forward = None;
          lifted_continuations = no_lifted_continuations
        };
      disable_inlining = Do_not_disable_inlining;
      disable_partial_application_stub_generation = false;
      inlining_state = Inlining_state.default ~round;
      inlining_history_tracker =
        Inlining_history.Tracker.empty (Current_unit.get_cu_exn ());
      fdo_unspecialized_copies = Code_id.Map.empty
    }
  in
  let typing_env = TE.create ~machine_width ~resolver in
  { unit_info;
    closure_info = Closure_info.not_in_a_closure;
    source_context;
    continuation_context =
      { specialization_cost = Specialization_cost.cannot_specialize At_toplevel;
        lifting_analysis = empty_lifting_analysis;
        join_analysis = None
      };
    runtime_context = { at_unit_toplevel = true; is_cold = false };
    typing_env;
    variables_defined_at_toplevel = Variable.Set.empty;
    cse = CSE.empty;
    comparison_results = Variable.Map.empty;
    are_rebuilding_terms = Are_rebuilding_terms.are_rebuilding;
    all_code = Code_id.Map.empty
  }

let[@inline] map_source_context t f =
  { t with source_context = (f [@inlined hint]) t.source_context }

let[@inline] map_delayed_rewrites t f =
  map_source_context t (fun source_context ->
      { source_context with
        delayed_rewrites = (f [@inlined hint]) source_context.delayed_rewrites
      })

let ppf_dump t = t.unit_info.ppf_dump

let all_code t = t.all_code

let machine_width t = t.unit_info.machine_width

let resolver t = TE.resolver t.typing_env

let typing_env t = t.typing_env

let round t = t.unit_info.round

let get_continuation_scope t = TE.current_scope t.typing_env

let source_context t = t.source_context

let delayed_rewrites t = (source_context t).delayed_rewrites

let disable_inlining t = (source_context t).disable_inlining

let disable_partial_application_stub_generation t =
  (source_context t).disable_partial_application_stub_generation

let inlined_attribute_to_forward t =
  (delayed_rewrites t).inlined_attribute_to_forward

let propagating_float_consts t = t.unit_info.propagating_float_consts

let unit_toplevel_exn_continuation t =
  t.unit_info.unit_toplevel_exn_continuation

let unit_toplevel_return_continuation t =
  t.unit_info.unit_toplevel_return_continuation

let unit_toplevel_alloc_region t = t.unit_info.unit_toplevel_alloc_region

let at_unit_toplevel t = t.runtime_context.at_unit_toplevel

let is_defined_at_toplevel t var =
  Variable.Set.mem var t.variables_defined_at_toplevel

let get_inlining_state t = t.source_context.inlining_state

let set_inlining_state t inlining_state =
  map_source_context t (fun source_context ->
      { source_context with inlining_state })

let inlining_history_tracker t = t.source_context.inlining_history_tracker

let relative_history t =
  Inlining_history.Tracker.relative t.source_context.inlining_history_tracker

let set_inlining_history_tracker inlining_history_tracker t =
  map_source_context t (fun source_context ->
      { source_context with inlining_history_tracker })

let increment_continuation_scope t =
  { t with typing_env = TE.increment_scope t.typing_env }

let bump_current_level_scope t =
  { t with typing_env = TE.bump_current_level_scope t.typing_env }

let enter_stub_function t =
  { t with
    source_context =
      { t.source_context with
        disable_inlining = Disable_inlining Stub;
        disable_partial_application_stub_generation =
          Flambda_features.simplify_stubs ()
          || t.source_context.disable_partial_application_stub_generation
      }
  }

let enter_set_of_closures
    { unit_info;
      closure_info = _;
      continuation_context = _;
      typing_env;
      source_context =
        { delayed_rewrites = { fdo_inlined_at; fdo_copied_at; _ };
          disable_inlining;
          disable_partial_application_stub_generation;
          inlining_state;
          inlining_history_tracker;
          fdo_unspecialized_copies
        };
      runtime_context = _;
      variables_defined_at_toplevel;
      cse = _;
      comparison_results = _;
      are_rebuilding_terms;
      all_code
    } =
  { unit_info;
    closure_info = Closure_info.in_a_set_of_closures;
    continuation_context =
      { specialization_cost = Specialization_cost.cannot_specialize At_toplevel;
        join_analysis = None;
        lifting_analysis = empty_lifting_analysis
      };
    runtime_context = { at_unit_toplevel = false; is_cold = false };
    typing_env = TE.closure_env typing_env;
    source_context =
      { delayed_rewrites =
          { no_delayed_rewrites with
            fdo_copied_at =
              (match fdo_inlined_at with
              | Some _ ->
                fdo_inlined_at
                (* The set of closures is specialized with this inlining. *)
              | None -> fdo_copied_at (* Propagate from parent. *))
          };
        disable_inlining;
        disable_partial_application_stub_generation;
        inlining_state;
        inlining_history_tracker;
        fdo_unspecialized_copies
      };
    variables_defined_at_toplevel;
    cse = CSE.empty;
    comparison_results = Variable.Map.empty;
    are_rebuilding_terms;
    all_code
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
          ~machine_width:(machine_width t))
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
  Code_id.Map.mem id t.all_code
  || Exported_code.mem id (t.unit_info.get_imported_code ())

let find_code_metadata_exn t id =
  match Code_id.Map.find id t.all_code with
  | code -> Code.code_metadata code
  | exception Not_found -> (
    (* We don't care which unit the metadata is coming from, so if we have
       already loaded the metadata in imported code, return it. *)
    match Exported_code.find_exn (t.unit_info.get_imported_code ()) id with
    | code_or_metadata -> Code_or_metadata.code_metadata code_or_metadata
    | exception Not_found ->
      (* Sometimes the metadata is not properly reexported; try to force loading
         it. *)
      let (_ : T.Serializable_env.t option) =
        TE.resolver t.typing_env (Code_id.get_compilation_unit id)
      in
      Code_or_metadata.code_metadata
        (Exported_code.find_exn (t.unit_info.get_imported_code ()) id))

let find_code_exn t id =
  match Code_id.Map.find_or_null id t.all_code with
  | This code -> Code_or_metadata.create code
  | Null ->
    (* We might have already loaded the metadata, from another unit that
       references it. However we force loading of the corresponding .cmx to make
       sure that we will have access to the actual code (assuming the .cmx isn't
       missing). *)
    let (_ : T.Serializable_env.t option) =
      TE.resolver t.typing_env (Code_id.get_compilation_unit id)
    in
    Exported_code.find_exn (t.unit_info.get_imported_code ()) id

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
    source_context =
      { t.source_context with
        disable_inlining = Disable_inlining disable_inlining_reason
      };
    are_rebuilding_terms = Are_rebuilding_terms.are_not_rebuilding
  }

let set_disable_inlining t reason =
  { t with
    source_context =
      { t.source_context with disable_inlining = Disable_inlining reason }
  }

let set_rebuild_terms t =
  { t with are_rebuilding_terms = Are_rebuilding_terms.are_rebuilding }

let are_rebuilding_terms t = t.are_rebuilding_terms

let enter_closure code_id ~return_continuation ~exn_continuation ~my_closure
    ~my_alloc_region ~loopify_state ~is_cold t =
  { t with
    closure_info =
      Closure_info.in_a_closure code_id ~return_continuation ~exn_continuation
        ~my_closure ~my_alloc_region ~loopify_state;
    runtime_context = { at_unit_toplevel = false; is_cold }
  }

let closure_info t = t.closure_info

let inlining_arguments { source_context = { inlining_state; _ }; _ } =
  Inlining_state.arguments inlining_state

let set_inlining_arguments arguments t =
  { t with
    source_context =
      { t.source_context with
        inlining_state =
          Inlining_state.with_arguments arguments
            t.source_context.inlining_state
      }
  }

let inlined_attribute_to_forward_through_inlined_apply t ~from_apply_expr
    ~inlined_attribute =
  match (inlined_attribute : Inlined_attribute.t) with
  | Forward_inlined ->
    Option.map
      (fun (inlined, ~forwarded_from) ->
        ( inlined,
          ~forwarded_from:(Inlined_debuginfo.merge forwarded_from
                             ~from_apply_expr) ))
      (delayed_rewrites t).inlined_attribute_to_forward
  | ( Always_inlined _ | Hint_inlined | Never_inlined | Unroll _
    | Default_inlined ) as inlined ->
    Some (inlined, ~forwarded_from:from_apply_expr)

let merge_inlined_debuginfo_and_forward_inlined_attribute t ~from_apply_expr
    ~inlined_attribute =
  let inlined_attribute_to_forward =
    inlined_attribute_to_forward_through_inlined_apply t ~from_apply_expr
      ~inlined_attribute
  in
  map_delayed_rewrites t (fun delayed_rewrites ->
      { delayed_rewrites with
        inlined_attribute_to_forward;
        inlined_debuginfo =
          Inlined_debuginfo.merge delayed_rewrites.inlined_debuginfo
            ~from_apply_expr
      })

let add_inlined_debuginfo t dbg =
  Inlined_debuginfo.rewrite (delayed_rewrites t).inlined_debuginfo dbg

let rewrite_fdo_counter t counter =
  let { fdo_inlined_at; fdo_copied_at; _ } = delayed_rewrites t in
  let counter =
    Option.fold fdo_copied_at ~none:counter ~some:(fun at ->
        Fdo_counter.specialize counter ~at)
  in
  Option.fold fdo_inlined_at ~none:counter ~some:(fun at ->
      Fdo_counter.inline counter ~at)

let rewrite_fdo_annotation t annotation =
  Fdo_annotation.map (rewrite_fdo_counter t) annotation

let add_fdo_unspecialized_copy t code_id =
  match (delayed_rewrites t).fdo_copied_at with
  | None -> t
  | Some copied_at ->
    map_source_context t (fun source_context ->
        { source_context with
          fdo_unspecialized_copies =
            Code_id.Map.add code_id copied_at
              source_context.fdo_unspecialized_copies
        })

let enter_inlined_apply ~called_code ~apply ~was_inline_always t =
  let arguments =
    let arguments = Inlining_state.arguments t.source_context.inlining_state in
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
      (Inlining_state.increment_depth t.source_context.inlining_state ~is_stub
         ~by:increment)
  in
  let inlined_debuginfo =
    Inlined_debuginfo.create ~called_code_id:(Code.code_id called_code)
      ~apply_dbg:(Apply.dbg apply)
  in
  let inlined_attribute_to_forward =
    inlined_attribute_to_forward_through_inlined_apply t
      ~from_apply_expr:inlined_debuginfo
      ~inlined_attribute:(Apply.inlined apply)
  in
  { t with
    source_context =
      { t.source_context with
        delayed_rewrites =
          { t.source_context.delayed_rewrites with
            inlined_debuginfo;
            fdo_inlined_at = Apply.callsite_counter apply;
            fdo_copied_at =
              (* The code is already completely simplified (so the counters are
                 rewritten) except for the case when we inline code from the set
                 of closures currently being simplified. *)
              Code_id.Map.find_opt (Code.code_id called_code)
                t.source_context.fdo_unspecialized_copies;
            inlined_attribute_to_forward
          };
        inlining_state;
        inlining_history_tracker =
          Inlining_history.Tracker.enter_inlined_apply
            ~callee:(Code.absolute_history called_code)
            ~dbg:(Apply.dbg apply)
            ~apply_relative_history:(Apply.relative_history apply)
            t.source_context.inlining_history_tracker
      }
  }

let generate_phantom_lets t =
  Flambda_features.debug ()
  && Flambda_features.Expert.phantom_lets ()
  (* It would be a waste of time generating phantom lets when not rebuilding
     terms, since they have no effect on cost metrics. *)
  && Are_rebuilding_terms.do_rebuild_terms (are_rebuilding_terms t)

let with_typing_acc typing_acc t =
  { t with typing_env = TE.with_typing_acc t.typing_env typing_acc }

let with_join_analysis join_analysis t =
  { t with
    continuation_context = { t.continuation_context with join_analysis }
  }

let join_analysis t = t.continuation_context.join_analysis

let map_join_analysis t ~f =
  match t.join_analysis with
  | None -> t
  | Some analysis ->
    let analysis' = f analysis in
    if analysis' == analysis
    then t
    else { t with join_analysis = Some analysis' }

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

let lifted_continuations t = (delayed_rewrites t).lifted_continuations

let with_lifted_continuations t lifted_continuations =
  map_delayed_rewrites t (fun delayed_rewrites ->
      { delayed_rewrites with lifted_continuations })

let add_lifted_continuation t cont ~free_vars ~is_exn_handler =
  let lifted = lifted_continuations t in
  with_lifted_continuations t
    { lifted with
      continuations =
        Continuation.Map.add cont
          (free_vars, ~is_exn_handler)
          lifted.continuations
    }

let enter_set_of_handlers t ~lifted_free_vars ~lifted_params ~is_cold
    ~at_unit_toplevel =
  let free_var_args =
    List.fold_left2
      (fun free_var_args free_var param ->
        Variable.Map.add
          (Lifted_free_var.var free_var)
          (Bound_parameter.simple param)
          free_var_args)
      (lifted_continuations t).free_var_args lifted_free_vars
      (Bound_parameters.to_list lifted_params)
  in
  let t =
    with_lifted_continuations t { (lifted_continuations t) with free_var_args }
  in
  { t with
    continuation_context =
      { lifting_analysis = empty_lifting_analysis;
        specialization_cost = Specialization_cost.can_specialize ();
        join_analysis = None
      };
    runtime_context = { at_unit_toplevel; is_cold }
  }

let for_resimplification t =
  (* CR bclement and yusumez: this does not reset inlining histories *)
  map_source_context t (fun source_context ->
      { source_context with delayed_rewrites = no_delayed_rewrites })

let has_lifted_params t cont =
  Continuation.Map.mem cont (lifted_continuations t).continuations

let rec lifted_free_var_arg t var =
  (* We are calling a continuation that was lifted out of a context defining
     [var], and we must now figure out what is the new name of [var] in the
     current context.

     Note that we need to look up lifted variables in the [free_var_args] map
     repeatedly in case of nested lifting (when we decide to specialize a
     continuation that was already being lifted). Consider the following
     example: *)

  (*
   * let cont k x =
   *   let var = prim1 in
   *   let cont k0 () =
   *     let cont k2 () = k3 var in
   *     switch y with
   *     | 0 -> k4 ()
   *     | 1 -> k5 ()
   *   in
   *   switch x with
   *   | 0 -> k0 ()
   *   | 1 -> k1 ()
   *)

  (* Suppose we decide to specialize [k]. Then, we must lift [k0] out of [k],
     and [k0] gets a lifted param [var'] for [var].

     Suppose then that we decide to also specialize [k0], so that we must lift
     [k2] out of it: [k2] gets a lifted param [var''] for [var'], since it is in
     the scope of the [let cont] for [k2].

     When simplifying the occurrence of [var] in [k2], we must first resolve
     [var] to [var'] (corresponding to the lifting of [k0] out of [k]), then
     resolve [var'] to [var''] (corresponding to the lifting of [k2] out of
     [k0]).

     The alternative would be to eagerly resolve the lifted variables when
     creating the lifted parameters of [k2], but that would be quadratic without
     an inverse map. *)
  match Variable.Map.find_opt var (lifted_continuations t).free_var_args with
  | None -> None
  | Some arg -> (
    match Simple.must_be_var arg with
    | None -> Some arg
    | Some (arg_var, _coercion) -> (
      match lifted_free_var_arg t arg_var with
      | None -> Some arg
      | Some _ as arg -> arg))

let lifted_args t cont =
  match
    Continuation.Map.find_opt cont (lifted_continuations t).continuations
  with
  | None -> None
  | Some (free_vars, ~is_exn_handler) ->
    let args =
      List.map
        (fun free_var ->
          match lifted_free_var_arg t (Lifted_free_var.var free_var) with
          | Some arg -> free_var, arg
          | None ->
            Misc.fatal_errorf "No argument for lifted param %a of %a"
              Lifted_free_var.print free_var Continuation.print cont)
        free_vars
    in
    Some (args, ~is_exn_handler)

let add_lifted_args_to_apply_cont t apply_cont =
  match lifted_args t (Apply_cont.continuation apply_cont) with
  | None -> apply_cont
  | Some (lifted_args, ~is_exn_handler) ->
    let args = Apply_cont.args apply_cont in
    let lifted_args = List.map snd lifted_args in
    Apply_cont.update_args apply_cont
      ~args:
        (Lifted_free_var.place_lifted ~is_exn_handler ~lifted:lifted_args args)

let add_lifted_args_to_exn_continuation t exn_continuation =
  let exn_handler = Exn_continuation.exn_handler exn_continuation in
  match lifted_args t exn_handler with
  | None -> exn_continuation
  | Some (lifted_args, ~is_exn_handler) ->
    let extra_args = Exn_continuation.extra_args exn_continuation in
    if not is_exn_handler
    then
      Misc.fatal_errorf
        "Lifted continuation %a should be an exception handler but it is not"
        Continuation.print exn_handler;
    let lifted_extra_args =
      List.map
        (fun (free_var, arg) -> arg, Lifted_free_var.kind free_var)
        lifted_args
    in
    Exn_continuation.create ~exn_handler
      ~extra_args:
        (Lifted_free_var.place_lifted_exn_extra_args ~lifted:lifted_extra_args
           extra_args)

let add_liftable_let_cont t =
  let lifting_analysis = t.continuation_context.lifting_analysis in
  { t with
    continuation_context =
      { t.continuation_context with
        lifting_analysis =
          { lifting_analysis with
            cost_of_lifting =
              lifting_analysis.cost_of_lifting
              + lifting_analysis.num_variables_defined
          }
      }
  }

let cost_of_lifting_continuations_out_of_current_one t =
  t.continuation_context.lifting_analysis.cost_of_lifting

let is_cold t = t.runtime_context.is_cold

let mark_as_cold t =
  if is_cold t
  then t
  else { t with runtime_context = { t.runtime_context with is_cold = true } }

let map_specialization_cost ~f t =
  let specialization_cost = f t.continuation_context.specialization_cost in
  { t with
    continuation_context = { t.continuation_context with specialization_cost }
  }

let specialization_cost t = t.continuation_context.specialization_cost

(* CR mshinwell/gbury: we might be dropping [Enter_inlined_apply] context here
   when mixing code compiled in classic and Simplify modes *)

let for_code_motion ~origin ~destination =
  let at_unit_toplevel =
    (* We want [at_unit_toplevel = true] to mean "executed exactly once on all
       paths that reach the toplevel return continuation", but we can't compute
       that with simplify's traversal order.

       Instead, we use an under-approximation: we start simplifying a
       compilation unit with [at_unit_toplevel = true] and, when simplifying the
       handler of a continuation, we set [at_unit_toplevel] to [true] if only
       that continuation and the toplevel exception continuation are free in the
       body (any path that doesn't reach the toplevel return continuation either
       loops or reaches the toplevel exception continuation).

       When moving code, both the under-approximations from the [origin] and
       [destination] locations are valid, so we combine them (even though we
       usually expect the under-approximation at the [origin] location to be
       more precise). *)
    at_unit_toplevel origin || at_unit_toplevel destination
  in
  let is_cold = is_cold origin || is_cold destination in
  { destination with
    source_context = origin.source_context;
    runtime_context = { at_unit_toplevel; is_cold }
  }

let enter_switch_arm t ~is_cold:become_cold =
  let is_cold = is_cold t || become_cold in
  { t with runtime_context = { at_unit_toplevel = false; is_cold } }
