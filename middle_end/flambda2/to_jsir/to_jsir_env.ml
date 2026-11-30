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

type exn_handler =
  { addr : Jsir.Addr.t;
    exn_param : Jsir.Var.t;
    extra_args : Jsir.Var.t list
  }

type uninstantiated_code =
  { closure : Jsir.Var.t;
    projected_function_slots : Function_slot.Set.t
  }

type code_kind =
  | Shared
  | Uninstantiated of uninstantiated_code

type code =
  { fn : Jsir.Var.t;
    kind : code_kind;
    loc : Parse_info.t option
  }

type my_closure =
  { var : Variable.t;
    environment : Jsir.Var.t option
  }

type t =
  { offsets : Exported_offsets.t;
    module_symbol : Symbol.t;
    return_continuation : Continuation.t;
    exn_continuation : Continuation.t;
    continuations : Jsir.Addr.t Continuation.Map.t;
    exn_handlers : exn_handler Continuation.Map.t;
    vars : Jsir.Var.t Variable.Map.t;
    symbols : Jsir.Var.t Symbol.Map.t;
    code_ids : code Code_id.Map.t;
    static_sets_of_closures :
      (Symbol.t Function_slot.Lmap.t * Set_of_closures.t) Symbol.Map.t;
    my_closure : my_closure option
  }

let create ~offsets ~module_symbol ~return_continuation ~exn_continuation =
  { offsets;
    module_symbol;
    return_continuation;
    exn_continuation;
    continuations = Continuation.Map.empty;
    exn_handlers = Continuation.Map.empty;
    vars = Variable.Map.empty;
    symbols = Symbol.Map.empty;
    code_ids = Code_id.Map.empty;
    static_sets_of_closures = Symbol.Map.empty;
    my_closure = None
  }

let module_symbol t = t.module_symbol

let return_continuation t = t.return_continuation

let exn_continuation t = t.exn_continuation

let enter_function_body t ~return_continuation ~exn_continuation =
  { t with return_continuation; exn_continuation }

let add_continuation t cont addr =
  { t with continuations = Continuation.Map.add cont addr t.continuations }

let add_exn_handler t cont ~addr ~exn_param ~extra_args =
  { t with
    exn_handlers =
      Continuation.Map.add cont { addr; exn_param; extra_args } t.exn_handlers
  }

(* With [-g], name JSIR variables after the user-visible Flambda variables they
   stand for. When aliases share a JSIR variable, the first non-generated name
   wins. *)
let name_var fvar jvar =
  if Flambda_features.debug () && Variable.user_visible fvar
  then
    let name = Variable.name fvar in
    let generated =
      (String.length name > 1 && Char.equal name.[0] '*')
      || match name with "param" | "switcher" | "tag" -> true | _ -> false
    in
    match Jsir.Var.get_name jvar with
    | Some _ when generated || not (Jsir.Var.generated_name jvar) -> ()
    | Some _ | None -> Jsir.Var.set_name jvar ~generated name

let add_var t fvar jvar =
  name_var fvar jvar;
  { t with vars = Variable.Map.add fvar jvar t.vars }

let add_symbol_without_registering t symbol jvar =
  { t with symbols = Symbol.Map.add symbol jvar t.symbols }

let add_symbol t ~res symbol jvar =
  let t = add_symbol_without_registering t symbol jvar in
  t, To_jsir_result.register_symbol res symbol jvar

let add_code_id t code_id code =
  { t with code_ids = Code_id.Map.add code_id code t.code_ids }

let add_static_set_of_closures t ~closure_symbols set_of_closures =
  let static_sets_of_closures =
    Function_slot.Lmap.fold
      (fun _slot symbol sets ->
        Symbol.Map.add symbol (closure_symbols, set_of_closures) sets)
      closure_symbols t.static_sets_of_closures
  in
  { t with static_sets_of_closures }

let get_continuation_exn t cont = Continuation.Map.find cont t.continuations

let get_exn_handler_exn t cont = Continuation.Map.find cont t.exn_handlers

let get_var_exn t fvar = Variable.Map.find fvar t.vars

let get_symbol t ~res symbol =
  match Symbol.compilation_unit symbol |> Current_unit.is_current with
  | true -> Option.map (fun v -> v, res) (Symbol.Map.find_opt symbol t.symbols)
  | false ->
    let res, var = To_jsir_result.external_symbol_var res symbol in
    Some (var, res)

let get_symbol_exn t ~res symbol =
  match get_symbol t ~res symbol with
  | Some (v, res) -> v, res
  | None -> raise Not_found

let register_symbol_exn t ~res ?loc symbol =
  (* Using the map directly rather than using [get_symbol], because we don't
     want to load external symbols *)
  To_jsir_result.register_symbol res ?loc symbol
    (Symbol.Map.find symbol t.symbols)

let get_code_id_exn t code_id =
  match Code_id.Map.find_opt code_id t.code_ids with
  | Some code_id -> code_id
  | None ->
    Misc.fatal_errorf "Code ID %a not found in the environment" Code_id.print
      code_id

let get_static_set_of_closures t symbol =
  Symbol.Map.find_opt symbol t.static_sets_of_closures

let function_slot_index t slot =
  match Exported_offsets.function_slot_offset t.offsets slot with
  | Some (Live_function_slot { offset; size = _ }) -> Some offset
  | Some Dead_function_slot -> None
  | None ->
    Misc.fatal_errorf "No offset for function slot %a" Function_slot.print slot

let value_slot_index t slot =
  match Exported_offsets.value_slot_offset t.offsets slot with
  | Some (Live_value_slot { offset; size = _; is_scanned = _ }) -> Some offset
  | Some Dead_value_slot -> None
  | None ->
    Misc.fatal_errorf "No offset for value slot %a" Value_slot.print slot

let add_var_alias_of_var_exn t ~var ~alias_of =
  let jvar = get_var_exn t alias_of in
  add_var t var jvar

let add_symbol_alias_of_var_exn t ~res ~symbol ~alias_of =
  let jvar = get_var_exn t alias_of in
  add_symbol t ~res symbol jvar

let add_var_alias_of_symbol_exn t ~res ~var ~alias_of =
  let jvar, res =
    match get_symbol t ~res alias_of with
    | None ->
      Misc.fatal_errorf "Symbol %a not found in the environment" Symbol.print
        alias_of
    | Some (v, res) -> v, res
  in
  add_var t var jvar, res

let set_my_closure t my_closure var ~environment =
  let t = { t with my_closure = Some { var = my_closure; environment } } in
  add_var t my_closure var

let is_my_closure t var =
  match t.my_closure with
  | None -> false
  | Some my_closure -> Variable.equal var my_closure.var

let my_closure_environment_exn t =
  match t.my_closure with
  | Some { var = _; environment = Some environment } -> environment
  | Some { var = _; environment = None } | None ->
    Misc.fatal_error
      "The code being translated was not instantiated with an environment"
