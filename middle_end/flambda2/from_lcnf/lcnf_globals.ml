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
  | Inlined_constant of
      { decl : L.decl;
        value : L.value
      }
  | Lazy_constant of
      { decl : L.decl;
        index : int;
        force_decl : L.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
      }
  | Recomputed_constant of
      { decl : L.decl;
        compute_decl : L.decl;
        code_id : Code_id.t;
        function_slot : Function_slot.t;
        closure_symbol : Symbol.t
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
    lazy_count : int;
    components : Lcnf_dependencies.component list;
    erased : erased;
    found : found
  }

and found =
  { mutable strings : Symbol.t String_map.t;
        (** The symbols of the string literals, by contents. *)
    mutable string_count : int;
    mutable unsupported : string list;
        (** Most recent first, without duplicates. *)
    mutable unsupported_set : String_set.t;
    mutable runtime_used : bool;
    mutable erased_used : bool
  }

let is_static_literal (lit : L.lit) =
  match lit with
  | Nat n -> Option.is_some (int_of_string_opt n)
  | Bytes _ -> false
  | Str _ | U8 _ | U16 _ | U32 _ | U64 _ | Usize_lit _ | F64 _ | F32 _ -> true

type function_identifiers =
  { code_id : Code_id.t;
    function_slot : Function_slot.t;
    closure_symbol : Symbol.t
  }

let function_identifiers compilation_unit (decl : L.decl) =
  let name = Lcnf_names.mangle decl.name in
  { code_id =
      Code_id.create ~name ~slot_stamp:None ~debug:Debuginfo.none
        compilation_unit;
    function_slot =
      Function_slot.create compilation_unit ~name
        ~size:
          (Function_slot.size_from_arity
             ~num_complex_params:(List.length decl.params) ~is_tupled:false);
    closure_symbol = Lcnf_names.closure_symbol compilation_unit decl.name
  }

(** The values bound by code that only binds values and then returns one of
    them, and the variable returned. *)
let rec straight_line (c : L.code) values =
  match c with
  | Let (binder, value, k) -> straight_line k ((binder.var, value) :: values)
  | Uset (_, _, _, k) | Sset (_, _, _, k) -> straight_line k values
  | Ret var -> Some (values, var)
  | Jp _ | Jmp _ | Cases _ | Unreach -> None

let is_closed_term (decl : L.decl) =
  match decl.body with
  | Once _ -> true
  | Code _ | Init _ | Import _ | Extern _ | Extern_unsupported _ -> false

type closed_term =
  | Atom of L.value
  | Static
  | Recomputed
  | Computed

(** The functions of the runtime that a closed term may apply and still be
    recomputed at each use. These functions have no effects, cannot fail and are
    small enough to be inlined, so that when applied to literals they simplify
    to a constant. *)
let recomputable_externs =
  let widths = ["8"; "16"; "32"; "64"] in
  let sized prefix names =
    List.concat_map
      (fun width -> List.map (fun name -> prefix ^ width ^ "_" ^ name) names)
      widths
  in
  String_set.of_list
    (sized "lean_uint" ["of_nat"; "neg"]
    @ sized "lean_int" ["of_nat"; "of_int"; "neg"]
    @ [ "lean_usize_of_nat";
        "lean_usize_neg";
        "lean_isize_of_nat";
        "lean_isize_of_int";
        "lean_isize_neg";
        "lean_nat_to_int";
        "lean_int_neg";
        "lean_uint64_to_float";
        "lean_float_add";
        "lean_float_sub";
        "lean_float_mul";
        "lean_float_div";
        "lean_float_negate" ])

(** How a closed term is compiled. [decls] contains the declarations of the
    file, and [globals] the globals of the declarations that precede the closed
    term. *)
let closed_term ~constructors ~decls ~globals (c : L.code) =
  let is_function name =
    match (String_map.find_opt name decls : L.decl option) with
    | Some ({ params = _ :: _; body; _ } as decl) -> (
      match body with
      | Code _ -> true
      | Import _ -> L.is_boxed_only decl
      | Once _ | Init _ | Extern _ | Extern_unsupported _ -> false)
    | Some { params = []; _ } | None -> false
  in
  let is_atom (value : L.value) =
    match value with
    | Lit lit -> is_static_literal lit
    | Erased_value -> true
    | Pap (name, []) -> is_function name
    | Mk (name, _) -> (
      match String_map.find_opt name constructors with
      | Some (ctor : Lcnf_ctor.t) ->
        not (Lcnf_ctor.is_block (Lcnf_ctor.layout ctor))
      | None -> false)
    | Pap (_, _ :: _)
    | Ap _ | Plain_object _ | Oproj _ | Uproj _ | Sproj _ | Fap _ | Box _
    | Unbox _ | Ctor_index _ ->
      false
  in
  let is_static (value : L.value) =
    match value with
    | Mk (name, _) -> String_map.mem name constructors
    | Plain_object _ | Box _ | Unbox _ -> true
    | Fap (name, []) -> (
      match String_map.find_opt name globals with
      | Some (Inlined_constant _) -> true
      | Some (Constant { decl; symbol = _ }) -> is_closed_term decl
      | Some
          ( Function _ | Lazy_constant _ | Recomputed_constant _ | Imported _
          | Runtime _ | External _ | Missing_extern _ | Missing_declaration
          | Unsupported_global _ )
      | None ->
        false)
    | Lit _ | Erased_value | Pap _
    | Fap (_, _ :: _)
    | Ap _ | Oproj _ | Uproj _ | Sproj _ | Ctor_index _ ->
      is_atom value
  in
  let is_recomputable (value : L.value) =
    match value with
    | Fap (name, []) -> (
      match String_map.find_opt name globals with
      | Some (Inlined_constant _ | Recomputed_constant _) -> true
      | Some
          ( Function _ | Constant _ | Lazy_constant _ | Imported _ | Runtime _
          | External _ | Missing_extern _ | Missing_declaration
          | Unsupported_global _ )
      | None ->
        false)
    | Fap (name, _ :: _) -> (
      match (String_map.find_opt name decls : L.decl option) with
      | Some { body = Extern c_name; _ } ->
        String_set.mem c_name recomputable_externs
        && Option.is_some (Lcnf_runtime.field c_name)
      | Some
          { body = Code _ | Once _ | Init _ | Import _ | Extern_unsupported _;
            _
          }
      | None ->
        false)
    | Lit _ | Erased_value | Mk _ | Pap _ | Ap _ | Plain_object _ | Oproj _
    | Uproj _ | Sproj _ | Box _ | Unbox _ | Ctor_index _ ->
      is_atom value
  in
  match straight_line c [] with
  | None -> Computed
  | Some (values, result) -> (
    match List.assoc_opt result values with
    | Some value when is_atom value -> Atom value
    | Some _ | None ->
      if List.for_all (fun (_, value) -> is_static value) values
      then Static
      else if List.for_all (fun (_, value) -> is_recomputable value) values
      then Recomputed
      else Computed)

(** The declaration of the function that computes a closed term. *)
let force_decl (decl : L.decl) : L.decl =
  { decl with params = [L.synthetic_param ~hint:"unit" Void]; result = Tobject }

(** The same, for a closed term that is recomputed at each use. Lean marks
    closed terms as not to be inlined, but that only concerns Lean's own
    inliner. *)
let compute_decl (decl : L.decl) : L.decl =
  { decl with
    params = [L.synthetic_param ~hint:"unit" Void];
    inline = Always_inline
  }

let make_global compilation_unit ~constructors ~decls ~globals ~cyclic
    ~lazy_count (decl : L.decl) =
  let imported_unit = Lcnf_names.imported_unit ~importer:compilation_unit in
  let lazy_constant () =
    let force_decl = force_decl decl in
    let { code_id; function_slot; closure_symbol } =
      function_identifiers compilation_unit force_decl
    in
    Lazy_constant
      { decl;
        index = lazy_count;
        force_decl;
        code_id;
        function_slot;
        closure_symbol
      }
  in
  match decl.params, decl.body with
  | [], Import unit ->
    Constant
      { decl;
        symbol = Lcnf_names.constant_symbol (imported_unit unit) decl.name
      }
  | _ :: _, Import unit ->
    Imported
      { decl;
        closure_symbol =
          Lcnf_names.closure_symbol (imported_unit unit) decl.name
      }
  | [], Code _ when String_set.mem decl.name cyclic -> lazy_constant ()
  | [], (Code _ | Init _) ->
    Constant
      { decl; symbol = Lcnf_names.constant_symbol compilation_unit decl.name }
  | [], Once c -> (
    match closed_term ~constructors ~decls ~globals c with
    | Atom value -> Inlined_constant { decl; value }
    | Recomputed ->
      let compute_decl = compute_decl decl in
      let { code_id; function_slot; closure_symbol } =
        function_identifiers compilation_unit compute_decl
      in
      Recomputed_constant
        { decl; compute_decl; code_id; function_slot; closure_symbol }
    | Static when not (String_set.mem decl.name cyclic) ->
      Constant
        { decl; symbol = Lcnf_names.constant_symbol compilation_unit decl.name }
    | Static | Computed -> lazy_constant ())
  | _ :: _, (Init _ | Once _) ->
    Misc.fatal_errorf
      "Lcnf_globals: %s is a closed term or computed by an initialiser, and \
       has parameters (Lcnf.read_file checks that it has none)"
      decl.name
  | _ :: _, Code _ ->
    let arity = List.length decl.params in
    if arity > Lambda.max_arity ()
    then
      L.error
        "The Lean declaration %s has %d parameters; at most %d are supported"
        (L.display_name decl.name) arity (Lambda.max_arity ());
    let { code_id; function_slot; closure_symbol } =
      function_identifiers compilation_unit decl
    in
    Function { decl; code_id; function_slot; closure_symbol }
  | _ :: _, Extern c_name -> (
    match Lcnf_runtime.field c_name with
    | Some field -> Runtime { decl; field }
    | None
      when !Oxcaml_flags.lean_stub_missing_externs
           || !Oxcaml_flags.lean_library_unit
              && Lcnf_runtime.is_runtime_name c_name ->
      Missing_extern { decl; c_name }
    | None when Lcnf_runtime.is_runtime_name c_name ->
      (* A call by name of a function of Lean's runtime could not be linked. *)
      Unsupported_global
        ("is the primitive " ^ c_name
       ^ ", which the OxCaml Lean runtime does not implement")
    | None ->
      External
        { decl;
          symbol =
            Symbol.create
              (Symbol.external_symbols_compilation_unit ())
              (Linkage_name.of_string c_name)
        })
  | [], Extern c_name ->
    Unsupported_global
      ("names the external constant " ^ c_name
     ^ "; only external functions are supported")
  | _, Extern_unsupported reason -> Unsupported_global reason

(** The globals, and the number of them that are [Lazy_constant]. *)
let make_globals compilation_unit ~constructors ~components (program : L.t) =
  let missing =
    List.fold_left
      (fun globals name -> String_map.add name Missing_declaration globals)
      String_map.empty program.missing
  in
  let decls =
    List.fold_left
      (fun decls (decl : L.decl) -> String_map.add decl.name decl decls)
      String_map.empty program.decls
  in
  (* A constant or a closed term whose value depends on itself through a
     function cannot be defined before the code of that function. It is computed
     when first used instead. *)
  let cyclic =
    components
    |> List.concat_map (fun (component : Lcnf_dependencies.component) ->
        if Lcnf_dependencies.recursive component
        then
          List.map
            (fun (decl : L.decl) -> decl.name)
            (Lcnf_dependencies.decls component)
        else [])
    |> String_set.of_list
  in
  List.fold_left
    (fun (globals, lazy_count) (decl : L.decl) ->
      let global =
        make_global compilation_unit ~constructors ~decls ~globals ~cyclic
          ~lazy_count decl
      in
      let lazy_count =
        match global with
        | Lazy_constant _ -> lazy_count + 1
        | Function _ | Constant _ | Inlined_constant _ | Recomputed_constant _
        | Imported _ | Runtime _ | External _ | Missing_extern _
        | Missing_declaration | Unsupported_global _ ->
          lazy_count
      in
      String_map.add decl.name global globals, lazy_count)
    (missing, 0) program.decls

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
            String_map.add (Lcnf_ctor.layout ctor).ctor_name ctor acc)
          acc ctors)
      inductives String_map.empty
  in
  let components =
    Lcnf_dependencies.components program.decls ~init_order:program.init_order
  in
  let globals, lazy_count =
    make_globals compilation_unit ~constructors ~components program
  in
  { machine_width;
    compilation_unit;
    globals;
    inductives;
    constructors;
    lazy_count;
    components;
    erased = make_erased compilation_unit;
    found =
      { strings = String_map.empty;
        string_count = 0;
        unsupported = [];
        unsupported_set = String_set.empty;
        runtime_used = false;
        erased_used = false
      }
  }

let machine_width t = t.machine_width

let compilation_unit t = t.compilation_unit

let globals t = t.globals

let lazy_count t = t.lazy_count

let components t = t.components

let erased_code_id t = t.erased.erased_code_id

let erased_function_slot t = t.erased.erased_function_slot

let erased_symbol t = t.erased.erased_symbol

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
  t.found.erased_used <- true;
  Simple.symbol t.erased.erased_symbol

let string_symbol t contents =
  let found = t.found in
  match String_map.find_opt contents found.strings with
  | Some symbol -> symbol
  | None ->
    let symbol =
      Lcnf_names.string_symbol t.compilation_unit found.string_count
    in
    found.string_count <- found.string_count + 1;
    found.strings <- String_map.add contents symbol found.strings;
    symbol

let strings t = String_map.bindings t.found.strings

let record_unsupported t reason =
  let found = t.found in
  if not (String_set.mem reason found.unsupported_set)
  then (
    found.unsupported_set <- String_set.add reason found.unsupported_set;
    found.unsupported <- reason :: found.unsupported)

let unsupported t = List.rev t.found.unsupported

let record_runtime_use t = t.found.runtime_used <- true

let runtime_used t = t.found.runtime_used

let erased_used t = t.found.erased_used
