(******************************************************************************
 *                                  OxCaml                                    *
 *                                Jane Street                                 *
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

module L = Lcnf
module String_map = Misc.Stdlib.String.Map
module String_set = Misc.Stdlib.String.Set

type global =
  | Function of
      { decl : L.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
  | Constant of
      { decl : L.decl;
        symbol : Symbol.t
      }
  | Imported of
      { decl : L.decl;
        closure_symbol : Symbol.t
      }
  | Runtime of
      { decl : L.decl;
        field : int
      }
  | External of
      { decl : L.decl;
        symbol : Symbol.t
      }
  | Missing_extern of
      { decl : L.decl;
        c_name : string
      }
  | Missing_declaration
  | Unsupported_global of string

(** What stands for the values that Lean erases (types, proofs): a closure that
    returns itself, since Lean code may apply such a value, to any number of
    arguments, and expects it back. *)
type erased =
  { erased_code_id : Code_id.t;
    erased_function_slot : Function_slot.t;
    erased_symbol : Symbol.t
  }

type t =
  { machine_width : Target_system.Machine_width.t;
    compilation_unit : Compilation_unit.t;
    globals : global String_map.t;
    inductives : Lcnf_ctor.t list String_map.t;
    constructors : Lcnf_ctor.t String_map.t;
    mutable strings : Symbol.t String_map.t;
    mutable string_count : int;
    mutable unsupported : string list;
    mutable unsupported_set : String_set.t;
    mutable runtime_used : bool;
    erased : erased;
    mutable erased_used : bool
  }

let make_global compilation_unit (decl : L.decl) =
  let unit_of_name = Lcnf_names.unit_of_name in
  match decl.params, decl.body with
  | [], Import unit ->
    Constant
      { decl;
        symbol = Lcnf_names.constant_symbol (unit_of_name unit) decl.name
      }
  | _ :: _, Import unit ->
    Imported
      { decl;
        closure_symbol = Lcnf_names.closure_symbol (unit_of_name unit) decl.name
      }
  | [], (Code _ | Init _) ->
    Constant
      { decl; symbol = Lcnf_names.constant_symbol compilation_unit decl.name }
  | _ :: _, Init _ -> Unsupported_global "initialised function"
  | _ :: _, Code _ ->
    let name = Lcnf_names.mangle decl.name in
    let code_id =
      Code_id.create ~name ~slot_stamp:None ~debug:Debuginfo.none
        compilation_unit
    in
    let function_slot =
      Function_slot.create compilation_unit ~name
        ~size:
          (Function_slot.size_from_arity
             ~num_complex_params:(List.length decl.params) ~is_tupled:false)
    in
    Function
      { decl;
        code_id;
        function_slot;
        closure_symbol = Lcnf_names.closure_symbol compilation_unit decl.name
      }
  | _ :: _, Extern c_name -> (
    match Lcnf_runtime.field c_name with
    | Some field -> Runtime { decl; field }
    | None when !Oxcaml_flags.lean_stub_missing_externs ->
      Missing_extern { decl; c_name }
    | None ->
      External
        { decl;
          symbol =
            Symbol.create
              (Symbol.external_symbols_compilation_unit ())
              (Linkage_name.of_string c_name)
        })
  | [], Extern c_name -> Unsupported_global ("extern constant " ^ c_name)
  | _, Extern_unsupported reason -> Unsupported_global reason

let make_globals compilation_unit (program : L.t) =
  let missing =
    List.fold_left
      (fun globals name -> String_map.add name Missing_declaration globals)
      String_map.empty program.missing
  in
  List.fold_left
    (fun globals (decl : L.decl) ->
      String_map.add decl.name (make_global compilation_unit decl) globals)
    missing program.decls

let make_erased compilation_unit =
  let name = "lean_erased" in
  { erased_code_id =
      Code_id.create ~name ~slot_stamp:None ~debug:Debuginfo.none
        compilation_unit;
    erased_function_slot =
      Function_slot.create compilation_unit ~name
        ~size:
          (Function_slot.size_from_arity ~num_complex_params:1 ~is_tupled:false);
    erased_symbol = Lcnf_names.erased_symbol compilation_unit
  }

let create ~machine_width ~compilation_unit (program : L.t) =
  let inductives =
    List.fold_left
      (fun inductives (inductive : L.inductive) ->
        String_map.add inductive.type_name
          (Lcnf_ctor.number inductive)
          inductives)
      String_map.empty program.inductives
  in
  let constructors =
    String_map.fold
      (fun _ ctors acc ->
        List.fold_left
          (fun acc (ctor : Lcnf_ctor.t) ->
            String_map.add ctor.layout.ctor_name ctor acc)
          acc ctors)
      inductives String_map.empty
  in
  { machine_width;
    compilation_unit;
    globals = make_globals compilation_unit program;
    inductives;
    constructors;
    strings = String_map.empty;
    string_count = 0;
    unsupported = [];
    unsupported_set = String_set.empty;
    runtime_used = false;
    erased = make_erased compilation_unit;
    erased_used = false
  }

let find_global t name = String_map.find_opt name t.globals

let global_of_decl t (decl : L.decl) = String_map.find decl.name t.globals

let find_ctor t name = String_map.find_opt name t.constructors

let find_inductive t type_name = String_map.find_opt type_name t.inductives

let ctors_of_type t type_name =
  Option.value (find_inductive t type_name) ~default:[]

let target_int t n = Target_ocaml_int.of_int t.machine_width n

let tagged_int t n =
  Simple.const (Reg_width_const.tagged_immediate (target_int t n))

let erased t =
  t.erased_used <- true;
  Simple.symbol t.erased.erased_symbol

let string_symbol t contents =
  match String_map.find_opt contents t.strings with
  | Some symbol -> symbol
  | None ->
    let symbol = Lcnf_names.string_symbol t.compilation_unit t.string_count in
    t.string_count <- t.string_count + 1;
    t.strings <- String_map.add contents symbol t.strings;
    symbol

let strings t = String_map.bindings t.strings

let record_unsupported t reason =
  if not (String_set.mem reason t.unsupported_set)
  then (
    t.unsupported_set <- String_set.add reason t.unsupported_set;
    t.unsupported <- reason :: t.unsupported)

let unsupported t = List.rev t.unsupported

let record_runtime_use t = t.runtime_used <- true
