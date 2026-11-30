(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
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

open! Flambda.Import
open! Jsoo_imports.Import
module CIS = Code_id_or_symbol
module SCC = Strongly_connected_components.Make (Numbers.Int)

(** Definitions of a static group, emitted in dependency order. *)
type definition =
  | Code of Code_id.t * Code.t
      (** Binds one JSIR function for a piece of code. *)
  | Closures of Symbol.t Function_slot.Lmap.t * Set_of_closures.t
      (** Instantiates the [Uninstantiated] code of a statically allocated set
          of closures, binding its closure symbols. *)
  | Block of Symbol.t * Static_const.t
      (** Allocates a block-like static constant. *)

let definitions consts bound_static =
  Static_const_group.match_against_bound_static consts bound_static ~init:[]
    ~code:(fun acc code_id code -> Code (code_id, code) :: acc)
    ~deleted_code:(fun acc _ -> acc)
    ~set_of_closures:(fun acc ~closure_symbols soc ->
      Closures (closure_symbols, soc) :: acc)
    ~block_like:(fun acc symbol const -> Block (symbol, const) :: acc)
  |> List.rev |> Array.of_list

let code_ids_of_closure_symbols ~closure_symbols soc =
  let funs = Set_of_closures.function_decls soc |> Function_declarations.funs in
  Function_slot.Lmap.fold
    (fun slot symbol acc ->
      match
        (Function_slot.Map.find slot funs
          : Function_declarations.code_id_in_function_declaration)
      with
      | Deleted _ -> acc
      | Code_id { code_id; only_full_applications = _ } ->
        (symbol, code_id) :: acc)
    closure_symbols []

(* Map each code ID and symbol defined in this static group to the index of the
   definition that binds its JSIR variable. *)
let build_indices ~env definitions =
  let indices = ref CIS.Map.empty in
  let add name index = indices := CIS.Map.add name index !indices in
  Array.iteri
    (fun index -> function
      | Code (code_id, _) -> add (CIS.create_code_id code_id) index
      | Block (symbol, _) -> add (CIS.create_symbol symbol) index
      | Closures _ -> ())
    definitions;
  (* A [Shared] closure symbol aliases its code's [fn], so we have a second pass
     mapping it to that [Code] definition's index (if defined in this static
     group) rather than to [Closures]. *)
  Array.iteri
    (fun index -> function
      | Code _ | Block _ -> ()
      | Closures (closure_symbols, soc) ->
        List.iter
          (fun (symbol, code_id) ->
            match (To_jsir_env.get_code_id_exn env code_id).kind with
            | Uninstantiated _ -> add (CIS.create_symbol symbol) index
            | Shared -> (
              match CIS.Map.find_opt (CIS.create_code_id code_id) !indices with
              | None -> ()
              | Some index -> add (CIS.create_symbol symbol) index))
          (code_ids_of_closure_symbols ~closure_symbols soc))
    definitions;
  !indices

let add_dependency ~indices name deps =
  match CIS.Map.find_opt name indices with
  | None -> deps
  | Some index -> Numbers.Int.Set.add index deps

let add_symbol_dependencies ~indices free_names deps =
  Symbol.Set.fold
    (fun symbol deps -> add_dependency ~indices (CIS.create_symbol symbol) deps)
    (Name_occurrences.symbols free_names)
    deps

let add_value_slot_dependencies ~indices soc deps =
  Value_slot.Map.fold
    (fun _slot simple deps ->
      add_symbol_dependencies ~indices (Simple.free_names simple) deps)
    (Set_of_closures.value_slots soc)
    deps

let code_dependencies ~env ~indices code deps =
  let free_names = Code0.free_names_of_params_and_body code in
  let deps = add_symbol_dependencies ~indices free_names deps in
  let deps =
    Code_id.Set.fold
      (fun code_id deps ->
        add_dependency ~indices (CIS.create_code_id code_id) deps)
      (Name_occurrences.code_ids free_names)
      deps
  in
  (* Projecting a slot from a static closure symbol of the current unit is
     resolved statically to a sibling closure symbol or a value slot's simple,
     so those symbols become dependencies too. *)
  let projects_slots =
    not
      (Function_slot.Set.is_empty
         (Name_occurrences.function_slots_in_normal_projections free_names)
      && Value_slot.Set.is_empty
           (Name_occurrences.value_slots_in_normal_projections free_names))
  in
  if not projects_slots
  then deps
  else
    Symbol.Set.fold
      (fun symbol deps ->
        match To_jsir_env.get_static_set_of_closures env symbol with
        | None -> deps
        | Some (closure_symbols, soc) ->
          let deps =
            Function_slot.Lmap.fold
              (fun _slot symbol deps ->
                add_dependency ~indices (CIS.create_symbol symbol) deps)
              closure_symbols deps
          in
          add_value_slot_dependencies ~indices soc deps)
      (Name_occurrences.symbols free_names)
      deps

(* A set of closures with only [Shared] (or deleted) code emits nothing when
   instantiated, so it has no dependencies; otherwise it depends on its value
   slots and on the uninstantiated closures it applies. *)
let closures_dependencies ~env ~indices ~closure_symbols soc =
  let uninstantiated =
    List.filter
      (fun (_symbol, code_id) ->
        match (To_jsir_env.get_code_id_exn env code_id).kind with
        | Shared -> false
        | Uninstantiated _ -> true)
      (code_ids_of_closure_symbols ~closure_symbols soc)
  in
  match uninstantiated with
  | [] -> Numbers.Int.Set.empty
  | _ :: _ ->
    List.fold_left
      (fun deps (_symbol, code_id) ->
        add_dependency ~indices (CIS.create_code_id code_id) deps)
      (add_value_slot_dependencies ~indices soc Numbers.Int.Set.empty)
      uninstantiated

(* Build edges from each definition to the definitions it depends on. *)
let dependency_graph ~env ~indices definitions =
  Array.map
    (function
      | Code (_, code) ->
        code_dependencies ~env ~indices code Numbers.Int.Set.empty
      | Block (_, const) ->
        add_symbol_dependencies ~indices
          (Static_const.free_names const)
          Numbers.Int.Set.empty
      | Closures (closure_symbols, soc) ->
        closures_dependencies ~env ~indices ~closure_symbols soc)
    definitions

let symbols_bound_by ~indices component_set =
  CIS.Map.fold
    (fun name index symbols ->
      if Numbers.Int.Set.mem index component_set
      then
        CIS.pattern_match name
          ~code_id:(fun _ -> symbols)
          ~symbol:(fun symbol -> Symbol.Set.add symbol symbols)
      else symbols)
    indices Symbol.Set.empty

(* If [defer_initialise] is true, we first pre-allocate a mutable block, and
   patch the fields that refer to the cycle later - this is used when there is a
   cyclic dependency. Otherwise, we allocate and initialise the block
   together. *)
let with_allocated_blocks ~env ~res ~defer_initialise ~symbols_in_cycle
    definitions component ~f =
  let blocks =
    List.filter_map
      (fun index ->
        match definitions.(index) with
        | Block (symbol, const) -> Some (symbol, const)
        | Code _ | Closures _ -> None)
      component
  in
  let res =
    List.fold_left
      (fun res (symbol, const) ->
        if defer_initialise
        then
          To_jsir_static_const.preallocate_block_like ~env ~res
            ~symbols_in_cycle symbol const
        else To_jsir_static_const.block_like ~env ~res symbol const)
      res blocks
  in
  let res, result = f res in
  let res =
    if defer_initialise
    then
      List.fold_left
        (fun res (symbol, const) ->
          To_jsir_static_const.initialise_block_like ~env ~res ~symbols_in_cycle
            symbol const)
        res blocks
    else res
  in
  res, result

(* Reject a cycle containing both an uninstantiated closure and its own
   instantiation: instantiating requires calling the uninstantiated closure
   before the [Code] definitions of the cycle are bound. *)
let check_instantiations_in_cycle ~env ~indices definitions component
    component_set =
  List.iter
    (fun index ->
      match definitions.(index) with
      | Code _ | Block _ -> ()
      | Closures (closure_symbols, soc) ->
        List.iter
          (fun (symbol, code_id) ->
            match (To_jsir_env.get_code_id_exn env code_id).kind with
            | Shared -> ()
            | Uninstantiated _ -> (
              match CIS.Map.find_opt (CIS.create_code_id code_id) indices with
              | Some index when Numbers.Int.Set.mem index component_set ->
                Misc.fatal_errorf
                  "The closure %a is instantiated from code %a that depends on \
                   it, through a cycle of static definitions, which the JSIR \
                   translation does not support"
                  Symbol.print symbol Code_id.print code_id
              | Some _ | None -> ()))
          (code_ids_of_closure_symbols ~closure_symbols soc))
    component

let emit_definitions_for_component ~env ~res ~translate_body ~indices
    definitions component =
  let cyclic, component =
    match component with
    | SCC.No_loop index -> false, [index]
    | SCC.Has_loop component -> true, List.sort Int.compare component
  in
  let symbols_in_cycle =
    if cyclic
    then (
      let component_set = Numbers.Int.Set.of_list component in
      check_instantiations_in_cycle ~env ~indices definitions component
        component_set;
      symbols_bound_by ~indices component_set)
    else Symbol.Set.empty
  in
  (* Within a cycle: preallocate blocks, then instantiate closures (deferring
     value slots defined by the cycle), then bind [Code] closures consecutively
     for JSOO, and finally patch the preallocated blocks. *)
  with_allocated_blocks ~env ~res ~defer_initialise:cyclic ~symbols_in_cycle
    definitions component ~f:(fun res ->
      let res, patches =
        List.fold_left
          (fun (res, patches) index ->
            match definitions.(index) with
            | Block _ | Code _ -> res, patches
            | Closures (closure_symbols, soc) ->
              let res, patches' =
                To_jsir_set_of_closures.static_set_of_closures ~env ~res
                  ~symbols_in_cycle ~closure_symbols soc
              in
              res, patches' @ patches)
          (res, []) component
      in
      let res =
        List.fold_left
          (fun res index ->
            match definitions.(index) with
            | Block _ | Closures _ -> res
            | Code (code_id, code) ->
              To_jsir_static_const.code ~env ~res ~translate_body ~code_id code)
          res component
      in
      res, patches)

let translate ~env ~res ~translate_body bound_static consts =
  let env =
    Static_const_group.match_against_bound_static consts bound_static ~init:env
      ~code:(fun env code_id code ->
        To_jsir_static_const.prepare_code ~env ~code_id code)
      ~deleted_code:(fun env _ -> env)
      ~set_of_closures:(fun env ~closure_symbols:_ _ -> env)
      ~block_like:(fun env _ _ -> env)
  in
  let env =
    Static_const_group.match_against_bound_static consts bound_static ~init:env
      ~code:(fun env _ _ -> env)
      ~deleted_code:(fun env _ -> env)
      ~set_of_closures:(fun env ~closure_symbols soc ->
        To_jsir_set_of_closures.add_closure_symbols ~env ~closure_symbols soc)
      ~block_like:(fun env symbol _ ->
        To_jsir_env.add_symbol_without_registering env symbol
          (Jsir.Var.fresh ()))
  in
  let definitions = definitions consts bound_static in
  let indices = build_indices ~env definitions in
  let components =
    dependency_graph ~env ~indices definitions
    |> Array.mapi (fun index deps -> index, deps)
    |> Array.to_list
    |> SCC.stable_connected_components_sorted_from_roots_to_leaf
  in
  (* Edges point to dependencies, so visit leaves first. *)
  let res, patches =
    Array.fold_right
      (fun component (res, patches) ->
        let res, patches' =
          emit_definitions_for_component ~env ~res ~translate_body ~indices
            definitions component
        in
        res, patches' @ patches)
      components (res, [])
  in
  (* Emit all environment patches at the end of the static group, once every
     symbol in the group is bound and before any closure can be called. *)
  let res = List.fold_left To_jsir_result.add_instr_exn res patches in
  (* The registration of a closure symbol is given the location of its
     closure. *)
  let closure_locs =
    Static_const_group.match_against_bound_static consts bound_static
      ~init:Symbol.Map.empty
      ~code:(fun locs _ _ -> locs)
      ~deleted_code:(fun locs _ -> locs)
      ~set_of_closures:(fun locs ~closure_symbols soc ->
        To_jsir_set_of_closures.closure_symbol_locs ~env ~closure_symbols soc
        |> Symbol.Map.disjoint_union locs)
      ~block_like:(fun locs _ _ -> locs)
  in
  let symbols = Bound_static.symbols_being_defined bound_static in
  let res =
    Symbol.Set.fold
      (fun symbol res ->
        let loc = Symbol.Map.find_opt symbol closure_locs in
        To_jsir_env.register_symbol_exn env ~res ?loc symbol)
      symbols res
  in
  env, res
