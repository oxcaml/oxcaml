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
module Name = Lcnf.Name
module String_set = Misc.Stdlib.String.Set

type function_identifiers =
  { code_id : Code_id.t;
    function_slot : Function_slot.t;
    closure_symbol : Symbol.t
  }

type global =
  | Function of
      { decl : L.decl;
        ids : function_identifiers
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
        ids : function_identifiers
      }
  | Recomputed_constant of
      { decl : L.decl;
        ids : function_identifiers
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

type t =
  { machine_width : Target_system.Machine_width.t;
    compilation_unit : Compilation_unit.t;
    runtime : Lcnf_runtime.lookup;
    stub_missing_externs : bool;
    globals : global Name.Map.t;
    lazy_count : int;
    components : Lcnf_dependencies.component list
  }

let is_static_literal (lit : L.lit) =
  match lit with
  | Nat n -> Option.is_some (Lcnf_types.small_nat n)
  | Bytes _ -> false
  | Str _ | U8 _ | U16 _ | U32 _ | U64 _ | Usize_lit _ | F64 _ | F32 _ -> true

let decl_debuginfo_in compilation_unit (decl : L.decl) =
  match decl.loc with
  | None -> Debuginfo.none
  | Some loc ->
    let module S = Debuginfo.Scoped_location in
    let scopes =
      S.enter_value_definition
        ~scopes:
          (S.enter_compilation_unit ~scopes:S.empty_scopes compilation_unit)
        ~assume_zero_alloc:Zero_alloc_utils.Assume_info.none
        (Ident.create_local (L.Name.display decl.name))
    in
    Debuginfo.from_location (S.of_location ~scopes loc)

(** The identifiers of the function that the unit defines for a declaration. The
    function that computes a closed term has one parameter. *)
let function_identifiers compilation_unit (decl : L.decl) =
  let name = Lcnf_names.mangle decl.name in
  let num_complex_params = max 1 (List.length decl.params) in
  { code_id =
      Code_id.create ~name ~slot_stamp:None
        ~debug:(decl_debuginfo_in compilation_unit decl)
        compilation_unit;
    function_slot =
      Function_slot.create compilation_unit ~name
        ~size:
          (Function_slot.size_from_arity ~num_complex_params ~is_tupled:false);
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
let closed_term ~runtime ~decls ~globals (c : L.code) =
  let is_function name =
    match (Name.Map.find_opt name decls : L.decl option) with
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
    | Mk (ctor, _) -> not (Lcnf_ctor.is_block ctor)
    | Pap (_, _ :: _)
    | Ap _ | Plain_object _ | Oproj _ | Uproj _ | Sproj _ | Fap _ | Box _
    | Unbox _ | Ctor_index _ ->
      false
  in
  let is_static (value : L.value) =
    match value with
    | Mk _ | Plain_object _ | Box _ | Unbox _ -> true
    | Fap (name, []) -> (
      match Name.Map.find_opt name globals with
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
      match Name.Map.find_opt name globals with
      | Some (Inlined_constant _ | Recomputed_constant _) -> true
      | Some
          ( Function _ | Constant _ | Lazy_constant _ | Imported _ | Runtime _
          | External _ | Missing_extern _ | Missing_declaration
          | Unsupported_global _ )
      | None ->
        false)
    | Fap (name, _ :: _) -> (
      match (Name.Map.find_opt name decls : L.decl option) with
      | Some { body = Extern c_name; _ } ->
        String_set.mem c_name recomputable_externs
        && Option.is_some (Lcnf_runtime.field runtime c_name)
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
    match
      List.find_map
        (fun (var, value) ->
          if L.Var.equal var result then Some value else None)
        values
    with
    | Some value when is_atom value -> Atom value
    | Some _ | None ->
      if List.for_all (fun (_, value) -> is_static value) values
      then Static
      else if List.for_all (fun (_, value) -> is_recomputable value) values
      then Recomputed
      else Computed)

let make_global compilation_unit ~runtime ~imported_unit ~stub_missing_externs
    ~library_unit ~decls ~globals ~cyclic ~lazy_count (decl : L.decl) =
  let lazy_constant () =
    Lazy_constant
      { decl;
        index = lazy_count;
        ids = function_identifiers compilation_unit decl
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
  | [], Code _ when Name.Set.mem decl.name cyclic -> lazy_constant ()
  | [], (Code _ | Init _) ->
    Constant
      { decl; symbol = Lcnf_names.constant_symbol compilation_unit decl.name }
  | [], Once c -> (
    match closed_term ~runtime ~decls ~globals c with
    | Atom value -> Inlined_constant { decl; value }
    | Recomputed ->
      Recomputed_constant
        { decl; ids = function_identifiers compilation_unit decl }
    | Static when not (Name.Set.mem decl.name cyclic) ->
      Constant
        { decl; symbol = Lcnf_names.constant_symbol compilation_unit decl.name }
    | Static | Computed -> lazy_constant ())
  | _ :: _, (Init _ | Once _) ->
    Misc.fatal_errorf
      "Lcnf_globals: %a is a closed term or computed by an initialiser, and \
       has parameters (Lcnf.read_file checks that it has none)"
      Name.print decl.name
  | _ :: _, Code _ ->
    let arity = List.length decl.params in
    if arity > Lambda.max_arity ()
    then
      Lcnf_error.error ?loc:decl.loc
        (Too_many_parameters { decl = decl.name; params = arity });
    Function { decl; ids = function_identifiers compilation_unit decl }
  | _ :: _, Extern c_name -> (
    match Lcnf_runtime.field runtime c_name with
    | Some field -> Runtime { decl; field }
    | None
      when stub_missing_externs
           || (library_unit && Lcnf_runtime.is_runtime_name c_name) ->
      Missing_extern { decl; c_name }
    | None when Lcnf_runtime.is_runtime_name c_name ->
      (* A call by name of a function of Lean's runtime could not be linked. *)
      Unsupported_global
        ("is the primitive " ^ c_name
       ^ ", which the OxCaml Lean runtime does not implement")
    | None -> External { decl; symbol = Lcnf_names.external_symbol c_name })
  | [], Extern c_name ->
    Unsupported_global
      ("names the external constant " ^ c_name
     ^ "; only external functions are supported")
  | _, Extern_unsupported reason -> Unsupported_global reason

(** The globals, and the number of them that are [Lazy_constant]. *)
let make_globals compilation_unit ~runtime ~imported_unit ~stub_missing_externs
    ~library_unit ~components (program : L.t) =
  let missing =
    List.fold_left
      (fun globals name -> Name.Map.add name Missing_declaration globals)
      Name.Map.empty program.missing
  in
  let decls =
    List.fold_left
      (fun decls (decl : L.decl) -> Name.Map.add decl.name decl decls)
      Name.Map.empty program.decls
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
    |> Name.Set.of_list
  in
  List.fold_left
    (fun (globals, lazy_count) (decl : L.decl) ->
      let global =
        make_global compilation_unit ~runtime ~imported_unit
          ~stub_missing_externs ~library_unit ~decls ~globals ~cyclic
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
      Name.Map.add decl.name global globals, lazy_count)
    (missing, 0) program.decls

let create ~machine_width ~compilation_unit ~runtime ~imported_unit
    ~stub_missing_externs ~library_unit (program : L.t) =
  let components =
    Lcnf_dependencies.components program.decls ~init_order:program.init_order
  in
  let globals, lazy_count =
    make_globals compilation_unit ~runtime ~imported_unit ~stub_missing_externs
      ~library_unit ~components program
  in
  { machine_width;
    compilation_unit;
    runtime;
    stub_missing_externs;
    globals;
    lazy_count;
    components
  }

let machine_width t = t.machine_width

let compilation_unit t = t.compilation_unit

let runtime t = t.runtime

let stub_missing_externs t = t.stub_missing_externs

let globals t = t.globals

let lazy_count t = t.lazy_count

let components t = t.components

let find_global t name =
  match Name.Map.find_opt name t.globals with
  | Some global -> global
  | None ->
    Misc.fatal_errorf
      "Lcnf_globals: unknown declaration %a (Lcnf.read_file checks that each \
       is declared or missing)"
      Name.print name

let decl global =
  match global with
  | Function { decl; _ }
  | Constant { decl; _ }
  | Inlined_constant { decl; _ }
  | Lazy_constant { decl; _ }
  | Recomputed_constant { decl; _ }
  | Imported { decl; _ }
  | Runtime { decl; _ }
  | External { decl; _ }
  | Missing_extern { decl; _ } ->
    Some decl
  | Missing_declaration | Unsupported_global _ -> None

let global_of_decl t (decl : L.decl) = find_global t decl.name

let decl_debuginfo t decl = decl_debuginfo_in t.compilation_unit decl

let target_int t n = Target_ocaml_int.of_int t.machine_width n

let tagged_int t n =
  Simple.const (Reg_width_const.tagged_immediate (target_int t n))

let imported_units t =
  Name.Map.fold
    (fun _ global units ->
      match global with
      | Imported { closure_symbol = symbol; _ } | Constant { symbol; _ } ->
        Compilation_unit.Set.add (Symbol.compilation_unit symbol) units
      | Function _ | Inlined_constant _ | Lazy_constant _
      | Recomputed_constant _ | Runtime _ | External _ | Missing_extern _
      | Missing_declaration | Unsupported_global _ ->
        units)
    t.globals Compilation_unit.Set.empty
  |> Compilation_unit.Set.remove t.compilation_unit
