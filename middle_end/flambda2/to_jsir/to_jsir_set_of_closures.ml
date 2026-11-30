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

(* With [-g], closures are named after their functions. The Lambda to Flambda
   pass gives anonymous functions the name ["fn"], possibly followed by their
   location in square brackets, which we omit. *)
let name_closure slot var =
  if Flambda_features.debug () && Jsir.Var.generated_name var
  then
    let name = Function_slot.name slot in
    if not (String.equal name "fn" || String.starts_with ~prefix:"fn[" name)
    then Jsir.Var.set_name var name

let code_of_decl ~env
    (decl : Function_declarations.code_id_in_function_declaration) =
  match decl with
  | Deleted _ -> None
  | Code_id { code_id; only_full_applications = _ } ->
    Some (To_jsir_env.get_code_id_exn env code_id)

type resolved_slot =
  | Deleted
  | Shared of Jsir.Var.t
  | Uninstantiated of
      { fn : Jsir.Var.t;
        uninstantiated : To_jsir_env.uninstantiated_code;
        closure : Jsir.Var.t
      }

type slot =
  { slot : Function_slot.t;
    kind : resolved_slot
  }

let closure_of_slot { slot = _; kind } =
  match kind with
  | Deleted -> None
  | Shared fn -> Some fn
  | Uninstantiated { closure; fn = _; uninstantiated = _ } -> Some closure

let is_uninstantiated { slot = _; kind } =
  match kind with Uninstantiated _ -> true | Shared _ | Deleted -> false

let resolve_slots ~env ~instance_var soc =
  Set_of_closures.function_decls soc
  |> Function_declarations.funs_in_order |> Function_slot.Lmap.bindings
  |> List.map (fun (slot, decl) ->
      let kind =
        match code_of_decl ~env decl with
        | None -> Deleted
        | Some code -> (
          match code.kind with
          | Shared ->
            name_closure slot code.fn;
            Shared code.fn
          | Uninstantiated uninstantiated ->
            name_closure slot uninstantiated.closure;
            let closure = instance_var slot in
            name_closure slot closure;
            Uninstantiated { fn = code.fn; uninstantiated; closure })
      in
      { slot; kind })

let environment_fields ~env ~res ~slots ~deferred soc =
  let placeholder = Jsir.Var.fresh () in
  let res =
    To_jsir_result.add_instr_exn res
      (Let (placeholder, Constant (Int Targetint.zero)))
  in
  let value_slots, deferred_value_slots, res =
    Value_slot.Map.fold
      (fun slot simple (value_slots, deferred_value_slots, res) ->
        match To_jsir_env.value_slot_index env slot with
        | None -> value_slots, deferred_value_slots, res
        | Some index ->
          let var, res = To_jsir_shared.simple ~env ~res simple in
          if deferred simple
          then value_slots, (index, var) :: deferred_value_slots, res
          else (index, var) :: value_slots, deferred_value_slots, res)
      (Set_of_closures.value_slots soc)
      ([], [], res)
  in
  let function_slots =
    List.filter_map
      (fun { slot; kind = _ } -> To_jsir_env.function_slot_index env slot)
      slots
  in
  let size =
    List.fold_left
      (fun size index -> Int.max size (index + 1))
      0
      (function_slots @ List.map fst value_slots
      @ List.map fst deferred_value_slots)
  in
  let fields = Array.make size placeholder in
  List.iter (fun (index, var) -> fields.(index) <- var) value_slots;
  fields, deferred_value_slots, res

(* Build [Set_field] patches for fields unavailable at allocation time: deferred
   value slots (in static cycles) and sibling closures projected by the set. *)
let environment_patches ~env ~slots ~environment ~deferred_value_slots =
  let projected_function_slots =
    List.fold_left
      (fun acc { slot; kind } ->
        match kind with
        | Uninstantiated { uninstantiated; fn = _; closure = _ } ->
          Function_slot.Set.union acc
            ((* We don't include the slot referring to the function itself,
                because these are accessed via [my_closure] directly. *)
             Function_slot.Set.remove slot
               uninstantiated.projected_function_slots)
        | Shared _ | Deleted -> acc)
      Function_slot.Set.empty slots
  in
  let patched_closures =
    List.filter_map
      (fun ({ slot; kind = _ } as s) ->
        match closure_of_slot s with
        | Some closure when Function_slot.Set.mem slot projected_function_slots
          ->
          Option.map
            (fun index -> index, closure)
            (To_jsir_env.function_slot_index env slot)
        | Some _ | None -> None)
      slots
  in
  List.map
    (fun (index, var) : Jsir.instr ->
      Set_field (environment, index, Non_float, var))
    (deferred_value_slots @ patched_closures)

let emit_instantiations ~res ~environment slots =
  List.fold_left
    (fun res { slot = _; kind } ->
      match kind with
      | Uninstantiated { fn; uninstantiated = _; closure } ->
        let instantiation : Jsir.expr =
          Apply
            { f = fn;
              args = [environment];
              exact = true;
              yielding = Unyielding
            }
        in
        To_jsir_result.add_instr_exn res (Let (closure, instantiation))
      | Shared _ | Deleted -> res)
    res slots

let instantiate ~env ~res ~instance_var ~deferred soc =
  let slots = resolve_slots ~env ~instance_var soc in
  let closures = List.map closure_of_slot slots in
  if not (List.exists is_uninstantiated slots)
  then closures, res, []
  else
    let environment = Jsir.Var.fresh () in
    let fields, deferred_value_slots, res =
      environment_fields ~env ~res ~slots ~deferred soc
    in
    let patches =
      environment_patches ~env ~slots ~environment ~deferred_value_slots
    in
    let mutability : Jsir.mutability =
      match patches with [] -> Immutable | _ :: _ -> Maybe_mutable
    in
    let res =
      To_jsir_result.add_instr_exn res
        (Let (environment, Block (0, fields, NotArray, mutability)))
    in
    let res = emit_instantiations ~res ~environment slots in
    closures, res, patches

let dynamic_set_of_closures ~env ~res ~bound_vars soc =
  let closures, res, patches =
    instantiate ~env ~res
      ~instance_var:(fun _slot -> Jsir.Var.fresh ())
      ~deferred:(fun _simple -> false)
      soc
  in
  let res = List.fold_left To_jsir_result.add_instr_exn res patches in
  let env =
    List.fold_left2
      (fun env bound_var closure ->
        match closure with
        | None -> env
        | Some closure ->
          To_jsir_env.add_var env (Bound_var.var bound_var) closure)
      env bound_vars closures
  in
  env, res

let add_closure_symbols ~env ~closure_symbols soc =
  let funs = Set_of_closures.function_decls soc |> Function_declarations.funs in
  let env =
    Function_slot.Lmap.fold
      (fun slot symbol env ->
        let var =
          match code_of_decl ~env (Function_slot.Map.find slot funs) with
          | Some { kind = Shared; fn; loc = _ } -> fn
          | Some { kind = Uninstantiated _; fn = _; loc = _ } | None ->
            Jsir.Var.fresh ()
        in
        To_jsir_env.add_symbol_without_registering env symbol var)
      closure_symbols env
  in
  To_jsir_env.add_static_set_of_closures env ~closure_symbols soc

let static_set_of_closures ~env ~res ~symbols_in_cycle ~closure_symbols soc =
  let instance_var slot =
    let var, (_ : To_jsir_result.t) =
      To_jsir_env.get_symbol_exn env ~res
        (Function_slot.Lmap.find slot closure_symbols)
    in
    var
  in
  let deferred simple =
    Simple.pattern_match' simple
      ~const:(fun _ -> false)
      ~var:(fun _ ~coercion:_ -> false)
      ~symbol:(fun symbol ~coercion:_ -> Symbol.Set.mem symbol symbols_in_cycle)
  in
  let (_ : Jsir.Var.t option list), res, patches =
    instantiate ~env ~res ~instance_var ~deferred soc
  in
  res, patches

let closure_symbol_locs ~env ~closure_symbols soc =
  let funs = Set_of_closures.function_decls soc |> Function_declarations.funs in
  Function_slot.Lmap.fold
    (fun slot symbol locs ->
      match code_of_decl ~env (Function_slot.Map.find slot funs) with
      | None | Some { loc = None; fn = _; kind = _ } -> locs
      | Some { loc = Some loc; fn = _; kind = _ } ->
        Symbol.Map.add symbol loc locs)
    closure_symbols Symbol.Map.empty
