(******************************************************************************
 *                                  OxCaml                                    *
 *                           Leo Lee, Jane Street                             *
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

open! Jsoo_imports.Import

type initialisation =
  { value_slot_bindings : To_jsir_result.var_binding list;
    closures : To_jsir_shared.expr_binding list;
    aliases : To_jsir_result.var_binding list
  }

(* With [-g], closures are named after their functions. The Lambda to Flambda
   pass gives anonymous functions the name ["fn"], possibly followed by their
   location in square brackets, which we omit. *)
let name_closure slot fn_var =
  if Flambda_features.debug () && Jsir.Var.generated_name fn_var
  then
    let name = Function_slot.name slot in
    if not (String.equal name "fn" || String.starts_with ~prefix:"fn[" name)
    then Jsir.Var.set_name fn_var name

let prepare ~env ~res ~bindings ~add_to_env soc =
  let fun_decls = Set_of_closures.function_decls soc in
  let decls =
    Function_declarations.funs_in_order fun_decls |> Function_slot.Lmap.bindings
  in
  (* Return value-slot bindings, closures and alias bindings separately, as
     static groups may need to emit several sets of recursive closures as one
     consecutive run (since JSOO allows closures to refer to one another only if
     they are consecutive). *)
  let value_slot_bindings, res =
    Value_slot.Map.fold
      (fun slot simple (bindings, res) ->
        match To_jsir_env.get_value_slot env slot with
        | Some var ->
          (* This value slot has been used in the function body, so we should
             bind the used variable to the appropriate [Simple.t] *)
          let simple_var, res = To_jsir_shared.simple ~env ~res simple in
          ( { To_jsir_result.bound_var = var; defining_var = simple_var }
            :: bindings,
            res )
        | None ->
          (* This value slot is not used, so we don't need to do anything *)
          bindings, res)
      (Set_of_closures.value_slots soc)
      ([], res)
  in
  let env, res, closures, aliases =
    List.fold_left2
      (fun (env, res, closures, aliases) binding (slot, decl) ->
        match
          (decl : Function_declarations.code_id_in_function_declaration)
        with
        | Deleted _ -> env, res, closures, aliases
        | Code_id { code_id; only_full_applications = _ } ->
          let ({ addr;
                 params;
                 closure = fn_var;
                 closure_bound_with_code;
                 hint;
                 loc;
                 results
               }
                : To_jsir_env.code_id) =
            To_jsir_env.get_code_id_exn env code_id
          in
          name_closure slot fn_var;
          let closures =
            if closure_bound_with_code
            then closures (* The code definition will later bind its closure. *)
            else
              let expr : Jsir.expr =
                Closure (params, (addr, []), (hint, loc, results))
              in
              { To_jsir_shared.bound_var = fn_var; defining_expr = expr }
              :: closures
          in
          (* If this function slot is used, its corresponding variable should've
             already been added to the environment when the code using it was
             translated. We should make sure that this matches up with our
             preemptively declared closure variable for this closure. *)
          let aliases =
            match To_jsir_env.get_function_slot env slot with
            | None -> aliases
            | Some fn_var' ->
              { To_jsir_result.bound_var = fn_var'; defining_var = fn_var }
              :: aliases
          in
          let env, res, aliases' = add_to_env ~env ~res binding fn_var in
          env, res, closures, aliases' @ aliases)
      (env, res, [], []) bindings decls
  in
  env, res, { value_slot_bindings; closures = List.rev closures; aliases }

let explicit_closure_code_var ~res slot (jsir_slot : Jsir.function_slot)
    ~code_id ~code_var ~code_metadata ~only_full_applications =
  let slot_arity = Function_slot.arity slot in
  let code_arity =
    Flambda_arity.unarize_t (Code_metadata.params_arity code_metadata)
  in
  let code_results = To_jsir_env.code_results code_metadata in
  if
    Flambda_arity.equal_ignoring_subkinds slot_arity code_arity
    && jsir_slot.results = code_results
  then code_var, res
  else if
    only_full_applications
    && To_jsir_env.closures_cannot_be_applied code_metadata
  then
    (* The reaper changed this code's calling convention, so indirect calls
       cannot happen; direct calls (including cross-unit ones, see
       [To_jsir.is_called_as_code]) call the code directly. *)
    let res, code_var =
      To_jsir_result.invalid_code_var res ~arity:jsir_slot.arity
        ~results:jsir_slot.results
    in
    code_var, res
  else
    Misc.fatal_errorf
      "The function slot %a has arity %a and returns %d values, but its code \
       %a has arity %a and returns %d values"
      Function_slot.print slot Flambda_arity.print slot_arity jsir_slot.results
      Code_id.print code_id Flambda_arity.print code_arity code_results

let explicit_closure_code ~env ~res slot (jsir_slot : Jsir.function_slot)
    (decl : Function_declarations.code_id_in_function_declaration) =
  match decl with
  | Deleted _ ->
    (* The closure is never called, but there can still be projections from it,
       so it is allocated with code that fails when called (as [To_cmm] keeps
       the function slot). *)
    let res, code_var =
      To_jsir_result.invalid_code_var res ~arity:jsir_slot.arity
        ~results:jsir_slot.results
    in
    code_var, res
  | Code_id { code_id; only_full_applications } ->
    let ( ({ code_var; arity = _; results = _; loc = _ } : To_jsir_result.code),
          res ) =
      To_jsir_env.get_code_exn env ~res code_id
    in
    let code_metadata = To_jsir_env.code_metadata_exn env code_id in
    (* A unit inlining this body will allocate this set of closures itself, so
       export [code_id]. *)
    let res =
      if To_jsir_env.in_exported_code env
      then To_jsir_result.export_code res code_id
      else res
    in
    explicit_closure_code_var ~res slot jsir_slot ~code_id ~code_var
      ~code_metadata ~only_full_applications

let add_explicit_closure ~env (closures, res) closure_var (slot, decl) =
  match
    ( To_jsir_env.function_slot_offset env slot,
      (decl : Function_declarations.code_id_in_function_declaration) )
  with
  | None, Deleted _ ->
    ( closures,
      To_jsir_result.add_instr_exn res
        (Let (closure_var, Constant (Int Targetint.zero))) )
  | None, Code_id _ ->
    Misc.fatal_errorf "The function slot %a of a set of closures is dead"
      Function_slot.print slot
  | Some jsir_slot, (Deleted _ | Code_id _) ->
    let code_var, res = explicit_closure_code ~env ~res slot jsir_slot decl in
    name_closure slot closure_var;
    (closure_var, jsir_slot, code_var) :: closures, res

let explicit_value_slots ~env ~res soc =
  let value_slots, res =
    Value_slot.Map.fold
      (fun slot simple (value_slots, res) ->
        match To_jsir_env.value_slot_offset env slot with
        | None -> value_slots, res
        | Some offset ->
          let var, res = To_jsir_shared.simple ~env ~res simple in
          (offset, var) :: value_slots, res)
      (Set_of_closures.value_slots soc)
      ([], res)
  in
  let value_slots =
    List.sort
      (fun (offset1, _) (offset2, _) -> Int.compare offset1 offset2)
      value_slots
  in
  value_slots, res

(* Allocate a wasm_of_ocaml [Set_of_closures] for the first live function slot
   and project the remaining live function slots from it. [closure_vars] must
   match the order of [Function_declarations.funs_in_order]. *)
let explicit_set_of_closures ~env ~res ~closure_vars soc =
  let decls =
    Set_of_closures.function_decls soc
    |> Function_declarations.funs_in_order |> Function_slot.Lmap.bindings
  in
  let closures, res =
    List.fold_left2 (add_explicit_closure ~env) ([], res) closure_vars decls
  in
  match List.rev closures with
  | [] -> res
  | (first_closure, first_slot, _) :: other_closures as closures ->
    let value_slots, res = explicit_value_slots ~env ~res soc in
    let function_slots =
      List.map (fun (_, slot, code_var) -> slot, code_var) closures
    in
    let res =
      To_jsir_result.add_instr_exn res
        (Let (first_closure, Set_of_closures { function_slots; value_slots }))
    in
    List.fold_left
      (fun res (closure_var, slot, _) ->
        let projection : Jsir.expr =
          Project_function_slot
            { closure = first_closure; move_from = first_slot; move_to = slot }
        in
        To_jsir_result.add_instr_exn res (Let (closure_var, projection)))
      res other_closures

let dynamic_explicit_set_of_closures ~env ~res ~bound_vars soc =
  let closure_vars = List.map (fun _ -> Jsir.Var.fresh ()) bound_vars in
  let env =
    List.fold_left2
      (fun env bound_var closure_var ->
        To_jsir_env.add_var env (Bound_var.var bound_var) closure_var)
      env bound_vars closure_vars
  in
  env, explicit_set_of_closures ~env ~res ~closure_vars soc

let static_explicit_set_of_closures ~env ~res ~closure_symbols soc =
  let closure_vars, res =
    List.fold_right
      (fun symbol (closure_vars, res) ->
        let var, res = To_jsir_env.get_symbol_exn env ~res symbol in
        var :: closure_vars, res)
      (Function_slot.Lmap.data closure_symbols)
      ([], res)
  in
  explicit_set_of_closures ~env ~res ~closure_vars soc

let explicit_closure_symbol_locs ~env ~res ~closure_symbols soc =
  let funs = Set_of_closures.function_decls soc |> Function_declarations.funs in
  Function_slot.Lmap.fold
    (fun slot symbol (locs, res) ->
      match
        (Function_slot.Map.find slot funs
          : Function_declarations.code_id_in_function_declaration)
      with
      | Deleted _ -> locs, res
      | Code_id { code_id; only_full_applications = _ } -> (
        let ( ({ loc; code_var = _; arity = _; results = _ } :
                To_jsir_result.code),
              res ) =
          To_jsir_env.get_code_exn env ~res code_id
        in
        match loc with
        | None -> locs, res
        | Some loc -> Symbol.Map.add symbol loc locs, res))
    closure_symbols (Symbol.Map.empty, res)

let dynamic_set_of_closures ~env ~res ~bound_vars soc =
  let vars = List.map Bound_var.var bound_vars in
  let env, res, { value_slot_bindings; closures; aliases } =
    prepare ~env ~res ~bindings:vars
      ~add_to_env:(fun ~env ~res var fn_var ->
        To_jsir_env.add_var env var fn_var, res, [])
      soc
  in
  let res =
    List.fold_left
      (fun res { To_jsir_shared.bound_var; defining_expr } ->
        To_jsir_result.add_instr_exn res (Let (bound_var, defining_expr)))
      res closures
  in
  env, To_jsir_result.add_var_aliases_exn res (aliases @ value_slot_bindings)

let closure_symbol_locs ~env ~closure_symbols soc =
  let funs = Set_of_closures.function_decls soc |> Function_declarations.funs in
  Function_slot.Lmap.fold
    (fun slot symbol locs ->
      match
        (Function_slot.Map.find slot funs
          : Function_declarations.code_id_in_function_declaration)
      with
      | Deleted _ -> locs
      | Code_id { code_id; only_full_applications = _ } -> (
        match (To_jsir_env.get_code_id_exn env code_id).loc with
        | None -> locs
        | Some loc -> Symbol.Map.add symbol loc locs))
    closure_symbols Symbol.Map.empty

let prepare_static_set_of_closures ~env ~res ~closure_symbols soc =
  let add_to_env ~env ~res symbol fn_var =
    let var, res = To_jsir_env.get_symbol_exn env ~res symbol in
    env, res, [{ To_jsir_result.bound_var = var; defining_var = fn_var }]
  in
  let symbols = Function_slot.Lmap.data closure_symbols in
  let _env, res, initialisation =
    prepare ~env ~res ~bindings:symbols ~add_to_env soc
  in
  res, initialisation
