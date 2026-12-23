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

type code_id =
  { addr : Jsir.Addr.t;
    params : Jsir.Var.t list;
    closure : Jsir.Var.t;
    closure_bound_with_code : bool;
    hint : Optimization_hint.closure_hint option;
    loc : Parse_info.t option
  }

type t =
  { module_symbol : Symbol.t;
    at_unit_toplevel : bool;
    offsets : Exported_offsets.t;
    all_code : Exported_code.t;
    return_continuation : Continuation.t;
    exn_continuation : Continuation.t;
    continuations : Jsir.Addr.t Continuation.Map.t;
    exn_handlers : exn_handler Continuation.Map.t;
    vars : Jsir.Var.t Variable.Map.t;
    symbols : Jsir.Var.t Symbol.Map.t;
    code_ids : code_id Code_id.Map.t;
    function_slots : Jsir.Var.t Function_slot.Map.t;
    value_slots : Jsir.Var.t Value_slot.Map.t;
    traps : Continuation.t list;
    my_closure : Variable.t option;
    naked_immediates : Jsir.Var.t Jsir.Var.Map.t;
    delayed_tags : Jsir.Var.t Variable.Map.t
  }

let create ~module_symbol ~offsets ~all_code ~return_continuation
    ~exn_continuation =
  { module_symbol;
    at_unit_toplevel = true;
    offsets;
    all_code;
    return_continuation;
    exn_continuation;
    continuations = Continuation.Map.empty;
    exn_handlers = Continuation.Map.empty;
    vars = Variable.Map.empty;
    symbols = Symbol.Map.empty;
    code_ids = Code_id.Map.empty;
    function_slots = Function_slot.Map.empty;
    value_slots = Value_slot.Map.empty;
    traps = [];
    my_closure = None;
    naked_immediates = Jsir.Var.Map.empty;
    delayed_tags = Variable.Map.empty
  }

let module_symbol t = t.module_symbol

let return_continuation t = t.return_continuation

let exn_continuation t = t.exn_continuation

let enter_function_body t ~return_continuation ~exn_continuation =
  { t with
    return_continuation;
    exn_continuation;
    at_unit_toplevel = false;
    naked_immediates = Jsir.Var.Map.empty;
    delayed_tags = Variable.Map.empty
  }

let at_unit_toplevel t = t.at_unit_toplevel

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
  (* Symbols are values. *)
  To_jsir_target.set_kind_if_unset jvar Value;
  { t with symbols = Symbol.Map.add symbol jvar t.symbols }

let add_symbol t ~res symbol jvar =
  let t = add_symbol_without_registering t symbol jvar in
  t, To_jsir_result.register_symbol res symbol jvar

let add_code_id t code_id ~addr ~params ~closure ~closure_bound_with_code ~hint
    ~loc =
  let code_ids =
    Code_id.Map.add code_id
      { addr; params; closure; closure_bound_with_code; hint; loc }
      t.code_ids
  in
  { t with code_ids }

let add_function_slot t fslot jvar =
  { t with function_slots = Function_slot.Map.add fslot jvar t.function_slots }

let add_value_slot t vslot jvar =
  { t with value_slots = Value_slot.Map.add vslot jvar t.value_slots }

let get_continuation_exn t cont = Continuation.Map.find cont t.continuations

let get_exn_handler_exn t cont = Continuation.Map.find cont t.exn_handlers

let delayed_tag t fvar = Variable.Map.find_opt fvar t.delayed_tags

let get_var_exn t fvar =
  if Variable.Map.mem fvar t.delayed_tags
  then
    Misc.fatal_errorf
      "To_jsir_env.get_var_exn: the tagging of %a is delayed (see        \
       [To_jsir_shared.simple])"
      Variable.print fvar;
  Variable.Map.find fvar t.vars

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

let code_arity code_metadata =
  To_jsir_target.num_params_with_void_placeholders
    (Code_metadata.params_arity code_metadata)

let declare_code ~res code_id code_metadata =
  let loc =
    To_jsir_result.parse_info_of_debuginfo
      (Code_metadata.dbg code_metadata)
      ~pos:`End
  in
  let param_kinds, result_kind = To_jsir_target.code_kinds code_metadata in
  if List.compare_length_with param_kinds (code_arity code_metadata) <> 0
  then
    Misc.fatal_errorf "The code %a has %d parameter kinds, but its arity is %d"
      Code_id.print code_id (List.length param_kinds) (code_arity code_metadata);
  To_jsir_result.declare_code res code_id ~param_kinds ~result_kind ~loc

let code_or_metadata_exn t code_id =
  match Exported_code.find t.all_code code_id with
  | None ->
    Misc.fatal_errorf "No metadata for the code ID %a" Code_id.print code_id
  | Some code_or_metadata -> code_or_metadata

let code_metadata_exn t code_id =
  Code_or_metadata.code_metadata (code_or_metadata_exn t code_id)

let get_or_declare_code_exn t ~res code_id =
  match To_jsir_result.find_code res code_id with
  | Some code -> code, res
  | None ->
    let res, code = declare_code ~res code_id (code_metadata_exn t code_id) in
    code, res

let closures_cannot_be_applied code_metadata =
  match Code_metadata.first_complex_local_param code_metadata with
  | Never_partially_applied -> true
  | Index _ -> false

let function_slot_offset t slot : Jsir.function_slot option =
  match Exported_offsets.function_slot_offset t.offsets slot with
  | Some (Live_function_slot { offset; size = _ }) ->
    Some
      { offset;
        arity =
          To_jsir_target.num_params_with_void_placeholders
            (Function_slot.arity slot)
      }
  | Some Dead_function_slot -> None
  | None ->
    Misc.fatal_errorf "Missing offset for function slot %a" Function_slot.print
      slot

let value_slot_offset t slot =
  match Exported_offsets.value_slot_offset t.offsets slot with
  | Some (Live_value_slot { offset; size = _; is_scanned = _ }) -> Some offset
  | Some Dead_value_slot -> None
  | None ->
    Misc.fatal_errorf "Missing offset for value slot %a" Value_slot.print slot

let get_function_slot t fslot =
  Function_slot.Map.find_opt fslot t.function_slots

let get_function_slot_exn t fslot =
  Function_slot.Map.find fslot t.function_slots

let get_value_slot t vslot = Value_slot.Map.find_opt vslot t.value_slots

let get_value_slot_exn t vslot = Value_slot.Map.find vslot t.value_slots

let add_delayed_tag t fvar ~naked =
  { t with delayed_tags = Variable.Map.add fvar naked t.delayed_tags }

let remove_delayed_tag t fvar =
  { t with delayed_tags = Variable.Map.remove fvar t.delayed_tags }

let delayed_tags t = Variable.Map.bindings t.delayed_tags

let add_var_alias_of_var_exn t ~var ~alias_of =
  match delayed_tag t alias_of with
  | Some naked -> add_delayed_tag t var ~naked
  | None ->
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

let add_if_not_found map item ~mem ~add =
  if mem item map
  then map
  else
    let var = Jsir.Var.fresh () in
    add item var map

let add_function_slot_if_not_found t slot =
  { t with
    function_slots =
      add_if_not_found t.function_slots slot ~mem:Function_slot.Map.mem
        ~add:Function_slot.Map.add
  }

let add_value_slot_if_not_found t slot =
  { t with
    value_slots =
      add_if_not_found t.value_slots slot ~mem:Value_slot.Map.mem
        ~add:Value_slot.Map.add
  }

let set_my_closure t my_closure var =
  let t = { t with my_closure = Some my_closure } in
  add_var t my_closure var

let is_my_closure t var =
  match t.my_closure with
  | None -> false
  | Some my_closure -> Variable.equal var my_closure

let add_naked_immediate t ~tagged ~naked =
  { t with naked_immediates = Jsir.Var.Map.add tagged naked t.naked_immediates }

let naked_immediate t tagged = Jsir.Var.Map.find_opt tagged t.naked_immediates

let with_static_definitions scope ~from =
  { scope with
    symbols = from.symbols;
    code_ids = from.code_ids;
    function_slots = from.function_slots;
    value_slots = from.value_slots
  }
