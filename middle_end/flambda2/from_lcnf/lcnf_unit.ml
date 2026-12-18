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
module G = Lcnf_globals
module E = Lcnf_env
module B = Lcnf_build
module Calls = Lcnf_calls
module RE = Flambda2_simplify.Rebuilt_expr
module String_map = Misc.Stdlib.String.Map

type t =
  { body : RE.t;
    module_block_size : int;
    exported_symbols : Symbol.t list
  }

type translators =
  { function_code :
      recursive_group:string list option ->
      finish:(L.ty * (E.t -> Simple.t -> RE.t)) option ->
      L.decl ->
      Code_id.t ->
      L.code ->
      Code.t;
    code : E.t -> L.code -> RE.t
  }

type function_definition =
  { decl : L.decl;
    code_id : Code_id.t;
    function_slot : Function_slot.t;
    closure_symbol : Symbol.t;
    body : L.code;
    cell : (int * L.ty) option
        (** For the function that computes a closed term, the index at which the
            value is stored, and its type. *)
  }

type constant_body =
  | Compute of L.code
  | Compute_static of L.code
      (** A closed term made of literals and constructors. It contains nothing
          mutable, so the runtime has nothing to mark as shared. *)
  | Initialise of string  (** The result of running an [IO] action. *)
  | Force
      (** A constant that depends on itself through a function. It is computed
          when first used, by one of the functions defined with it (see
          {!Lcnf_globals.Lazy_constant}). *)

type constant_definition =
  { decl : L.decl;
    symbol : Symbol.t;
    body : constant_body
  }

(** The definitions required for a component. *)
type definition =
  | Functions of
      { recursive_group : string list option;
        functions : function_definition list;
        forced : constant_definition list
            (** The constants that depend on themselves through [functions]. *)
      }
  | Constant_definition of constant_definition
  | Cyclic_constants of
      { constants : constant_definition list;
        recursive_group : string list option;
        functions : function_definition list
      }
      (** Constants whose values depend on themselves in a way that is not
          supported, and the functions through which the dependency passes. This
          is the case if one of the constants is computed by an initialiser. *)
  | No_definition

let function_definition t (decl : L.decl) =
  match G.global_of_decl t decl, decl.body with
  | Function { code_id; function_slot; closure_symbol; decl = _ }, Code body ->
    Some { decl; code_id; function_slot; closure_symbol; body; cell = None }
  | ( Lazy_constant
        { force_decl; index; code_id; function_slot; closure_symbol; decl = _ },
      (Once body | Code body) ) ->
    Some
      { decl = force_decl;
        code_id;
        function_slot;
        closure_symbol;
        body;
        cell = Some (index, decl.result)
      }
  | ( Recomputed_constant
        { compute_decl; code_id; function_slot; closure_symbol; decl = _ },
      Once body ) ->
    Some
      { decl = compute_decl;
        code_id;
        function_slot;
        closure_symbol;
        body;
        cell = None
      }
  | ( ( Function _ | Imported _ | Constant _ | Inlined_constant _
      | Lazy_constant _ | Recomputed_constant _ | Runtime _ | External _
      | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
      (Code _ | Once _ | Init _ | Import _ | Extern _ | Extern_unsupported _) )
    ->
    None

let constant_definition t (decl : L.decl) =
  match G.global_of_decl t decl, decl.body with
  | Constant { symbol; decl = _ }, Code body ->
    Some { decl; symbol; body = Compute body }
  | Constant { symbol; decl = _ }, Once body ->
    Some { decl; symbol; body = Compute_static body }
  | Constant { symbol; decl = _ }, Init action ->
    Some { decl; symbol; body = Initialise action }
  | Lazy_constant _, Code _ ->
    let symbol = Lcnf_names.constant_symbol (G.compilation_unit t) decl.name in
    Some { decl; symbol; body = Force }
  | ( ( Function _ | Imported _ | Constant _ | Inlined_constant _
      | Lazy_constant _ | Recomputed_constant _ | Runtime _ | External _
      | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
      (Code _ | Once _ | Init _ | Import _ | Extern _ | Extern_unsupported _) )
    ->
    None

let definition t component =
  let recursive = Lcnf_dependencies.recursive component in
  let decls = Lcnf_dependencies.decls component in
  let functions = List.filter_map (function_definition t) decls in
  let recursive_group =
    if recursive
    then
      Some (List.map (fun (f : function_definition) -> f.decl.name) functions)
    else None
  in
  let constants = List.filter_map (constant_definition t) decls in
  let forced, others =
    List.partition
      (fun (constant : constant_definition) ->
        match constant.body with
        | Force -> true
        | Compute _ | Compute_static _ | Initialise _ -> false)
      constants
  in
  match functions, others with
  | [], [] -> No_definition
  | _ :: _, [] -> Functions { recursive_group; functions; forced }
  | [], [constant] when not recursive -> Constant_definition constant
  | _, _ :: _ -> Cyclic_constants { constants; recursive_group; functions }

(* Functions *)

(** Every domain can reach a constant. The runtime is therefore notified of each
    constant that is an object once it has been computed, in the same way that
    Lean's initialisers call [lean_mark_persistent]. [oxcaml_mark_persistent]
    marks as shared the objects that the constant refers to, such as arrays and
    references. The result of an [initialize] action is handled by
    [oxcaml_run_init] instead. [body] receives the constant. *)
let mark_persistent t env (ty : L.ty) value ~(body : Simple.t -> RE.t) =
  match ty with
  | Object | Tobject ->
    Calls.bind_call t env "persistent"
      (Calls.runtime_helper_call "oxcaml_mark_persistent" [value])
      ~body
  | Tagged | Erased | Void | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float
  | Float32 ->
    body value

(** The end of the function that computes a closed term. The value is boxed and
    marked as shared. It is then stored in the unit's array, unless another
    domain has already stored a value there. The function returns the array
    element, so that every use of the term yields the same object. The value is
    marked before it is stored, since other domains can reach it from that
    point. *)
let keep_closed_term (t : G.t) ~index ~ty (env : E.t) value =
  let unit = G.compilation_unit t in
  let unset = Simple.symbol (Lcnf_names.unset_symbol unit) in
  B.bind_boxed t env ty value ~body:(fun boxed ->
      mark_persistent t env ty boxed ~body:(fun shared ->
          B.bind_prim t env "closed_terms"
            (B.block_load t ~field:0
               (Simple.symbol (Lcnf_names.cells_symbol unit)))
            ~body:(fun cells ->
              B.bind_prim t env "stored"
                (B.cell_store_if_unset t ~index cells ~unset shared)
                ~body:(fun (_ : Simple.t) ->
                  B.bind_prim t env "kept" (B.cell_load t ~index cells)
                    ~body:(fun kept ->
                      B.apply_cont (E.return_continuation env) [kept])))))

let static_code t translators ~recursive_group (f : function_definition) =
  let finish =
    Option.map (fun (index, ty) -> ty, keep_closed_term t ~index ~ty) f.cell
  in
  ( Bound_static.Pattern.code f.code_id,
    Flambda.Static_const_or_code.create_code
      (translators.function_code ~recursive_group ~finish f.decl f.code_id
         f.body) )

(** Each function has its own set of closures, with no environment. *)
let static_closure code_id function_slot closure_symbol ~dbg =
  let function_decls =
    Function_declarations.create
      (Function_slot.Lmap.singleton function_slot
         (Function_declarations.Code_id
            { code_id; only_full_applications = false }))
  in
  ( Bound_static.Pattern.set_of_closures
      (Function_slot.Lmap.singleton function_slot closure_symbol),
    Flambda.Static_const_or_code.create_static_const
      (Static_const.set_of_closures
         (Set_of_closures.create ~value_slots:Value_slot.Map.empty ~dbg
            function_decls)) )

let define_functions t translators ~recursive_group functions ~body =
  match functions with
  | [] -> body
  | _ :: _ ->
    let patterns, consts =
      List.map (static_code t translators ~recursive_group) functions
      @ List.map
          (fun (f : function_definition) ->
            static_closure f.code_id f.function_slot f.closure_symbol
              ~dbg:(B.decl_debuginfo t f.decl))
          functions
      |> List.split
    in
    B.create_static_let t patterns consts ~body

(* Constants *)

(** Runs the [IO] action declared as [name] when the module is initialised.
    [body] receives its result. If the action returns an error, the program
    terminates. *)
let run_io_action t env name ~(body : Simple.t -> RE.t) =
  match Calls.full_application t env name [Erased_arg] with
  | Call call ->
    Calls.bind_call t env "io_result" call ~body:(fun result ->
        Calls.bind_call t env "io_value"
          (Calls.runtime_helper_call "oxcaml_run_init" [result])
          ~body)
  | Failing_application message ->
    Calls.fail_then t env message ~after:(body (G.tagged_int t 0))
  | Closure_value _ | Load_constant _ | Inline_value _ | Force_constant _
  | Unsupported_application _ ->
    Calls.unsupported_then t env
      "initialiser %s, which cannot be called as an IO action" name
      ~after:(body (G.tagged_int t 0))

(** A constant is computed when the module is initialised and stored (boxed if
    necessary) in a one-field block. [body] receives the stored value. *)
let define_constant t translators (env : E.t)
    ({ decl; symbol; body = constant_body } : constant_definition)
    ~(body : Simple.t -> RE.t) =
  let env = E.with_declaration env decl ~dbg:(B.decl_debuginfo t decl) in
  let store value =
    B.create_static_let t
      [Bound_static.Pattern.block_like symbol]
      [B.static_block [value]]
      ~body:(body value)
  in
  let compute constant_code ~share =
    let cont = Continuation.create ~name:"constant" () in
    let var, param =
      B.fresh_param decl.name (Lcnf_types.kind_of_ty decl.result)
    in
    B.let_cont cont [param]
      ~handler:(B.bind_boxed t env decl.result (Simple.var var) ~body:share)
      ~body:
        (L.in_declaration decl.name (fun () ->
             translators.code (E.with_return env cont decl.result) constant_code))
  in
  match constant_body with
  | Initialise action -> run_io_action t env action ~body:store
  | Compute constant_code ->
    compute constant_code ~share:(fun value ->
        mark_persistent t env decl.result value ~body:store)
  | Compute_static constant_code -> compute constant_code ~share:store
  | Force ->
    (* The constant is used here for the first time. The function that computes
       it has already marked it as shared. *)
    let binder = L.synthetic_param ~hint:decl.name decl.result in
    compute (Let (binder, Fap (decl.name, []), Ret binder.var)) ~share:store

(** Placeholders for constants that cannot be computed, so that their symbols
    are still defined. *)
let define_placeholders t (constants : constant_definition list) ~body =
  let patterns, consts =
    List.map
      (fun (constant : constant_definition) ->
        ( Bound_static.Pattern.block_like constant.symbol,
          B.static_block [G.tagged_int t 0] ))
      constants
    |> List.split
  in
  B.create_static_let t patterns consts ~body

(** Defines the given constants, in order. [body] receives the values of the
    constants. *)
let rec define_constants t translators env constants ~constant_values
    ~(body : constant_values:Simple.t String_map.t -> RE.t) =
  match constants with
  | [] -> body ~constant_values
  | (constant : constant_definition) :: constants ->
    define_constant t translators env constant ~body:(fun value ->
        let constant_values =
          String_map.add constant.decl.name value constant_values
        in
        define_constants t translators env constants ~constant_values ~body)

(** Defines everything in the given components, in order. [body] receives the
    values of the constants. *)
let rec define_components t translators env components ~constant_values
    ~(body : constant_values:Simple.t String_map.t -> RE.t) =
  match components with
  | [] -> body ~constant_values
  | component :: components -> (
    let rest ~constant_values =
      define_components t translators env components ~constant_values ~body
    in
    match definition t component with
    | Functions { recursive_group; functions; forced } ->
      let body =
        define_constants t translators env forced ~constant_values ~body:rest
      in
      define_functions t translators ~recursive_group functions ~body
    | Constant_definition constant ->
      define_constants t translators env [constant] ~constant_values ~body:rest
    | Cyclic_constants { constants; recursive_group; functions } ->
      let names =
        List.map
          (fun (constant : constant_definition) -> constant.decl.name)
          constants
      in
      let constant_values =
        List.fold_left
          (fun values name -> String_map.add name (G.tagged_int t 0) values)
          constant_values names
      in
      Calls.unsupported_then t env
        "constants defined in terms of themselves: %s"
        (String.concat ", " names)
        ~after:
          (define_placeholders t constants
             ~body:
               (define_functions t translators ~recursive_group functions
                  ~body:(rest ~constant_values)))
    | No_definition -> rest ~constant_values)

(* The module block and the string literals *)

(** The symbols defined by this unit that remain available to units compiled
    from other Lean modules, by being fields of the module block. *)
let defined_symbols t (decls : L.decl list) =
  List.filter_map
    (fun (decl : L.decl) ->
      match G.global_of_decl t decl, decl.body with
      | Function { closure_symbol; _ }, (Code _ | Init _) -> Some closure_symbol
      | Constant { symbol; _ }, (Code _ | Init _) -> Some symbol
      | Lazy_constant _, Code _ ->
        Some (Lcnf_names.constant_symbol (G.compilation_unit t) decl.name)
      (* Closed terms are only referred to by the code of their unit. *)
      | ( ( Function _ | Imported _ | Constant _ | Inlined_constant _
          | Lazy_constant _ | Recomputed_constant _ | Runtime _ | External _
          | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
          (Code _ | Once _ | Init _ | Import _ | Extern _ | Extern_unsupported _)
        ) ->
        None)
    decls

(** The module block. Its layout is described on {!Lcnf_unit.module_block_size}.
    [hidden] are the exported symbols. *)
let define_module_block t ~module_symbol (roots : L.decl list) ~hidden
    ~constant_values ~body =
  let closure name =
    match G.find_global t name with
    | Some (Function { closure_symbol; _ }) ->
      Some (Simple.symbol closure_symbol)
    | Some
        ( Imported _ | Constant _ | Inlined_constant _ | Lazy_constant _
        | Recomputed_constant _ | Runtime _ | External _ | Missing_extern _
        | Missing_declaration | Unsupported_global _ )
    | None ->
      None
  in
  let field (decl : L.decl) =
    match G.global_of_decl t decl with
    | Function { closure_symbol; _ } -> (
      if
        (* OxCaml code calls functions with boxed arguments only. Lean generates
           a boxed version of every function that takes or returns anything
           else. *)
        L.is_boxed_only decl
      then Simple.symbol closure_symbol
      else
        match closure (decl.name ^ "._boxed") with
        | Some boxed -> boxed
        | None ->
          L.error
            "The root %s takes or returns unboxed values, and there is no \
             declaration %s._boxed of its boxed version"
            (L.display_name decl.name) (L.display_name decl.name))
    | Constant _ | Lazy_constant _ -> (
      match String_map.find_opt decl.name constant_values with
      | Some value -> value
      | None ->
        L.error "The root %s is a constant that this unit does not define"
          (L.display_name decl.name))
    | Imported _ | Inlined_constant _ | Recomputed_constant _ | Runtime _
    | External _ | Missing_extern _ | Missing_declaration | Unsupported_global _
      ->
      (* The exporter only marks as roots the declarations that have code or are
         computed by an initialiser. *)
      L.error
        "The root %s is imported or external; expected a declaration with code \
         or computed by an initialiser"
        (L.display_name decl.name)
  in
  B.create_static_let t
    [Bound_static.Pattern.block_like module_symbol]
    [B.static_block (List.map field roots @ List.map Simple.symbol hidden)]
    ~body

(** String literals are static data defined ahead of everything else. *)
let define_strings t ~body =
  match G.strings t with
  | [] -> body
  | _ :: _ as strings ->
    let patterns, consts =
      List.map
        (fun (contents, symbol) ->
          ( Bound_static.Pattern.block_like symbol,
            Flambda.Static_const_or_code.create_static_const
              (Static_const.immutable_string contents) ))
        strings
      |> List.split
    in
    B.create_static_let t patterns consts ~body

(** The closure that represents erased values is defined ahead of everything
    else, if it is used. *)
let define_erased (t : G.t) ~erased_code ~body =
  if not (G.erased_used t)
  then body
  else
    let erased_code_id = G.erased_code_id t in
    let erased_function_slot = G.erased_function_slot t in
    let erased_symbol = G.erased_symbol t in
    let closure_pattern, closure =
      static_closure erased_code_id erased_function_slot erased_symbol
        ~dbg:Debuginfo.none
    in
    B.create_static_let t
      [Bound_static.Pattern.code erased_code_id; closure_pattern]
      [Flambda.Static_const_or_code.create_code (erased_code ()); closure]
      ~body

(** The closed terms that are computed when first used are stored in an array,
    which is created when the unit is initialised. Initially every element is
    the same marker block, which serves no other purpose. The array is mutable,
    so it cannot itself be static data. Instead, it is the field of a static
    block. *)
let define_closed_terms (t : G.t) env ~body =
  if G.lazy_count t = 0
  then body
  else
    let unset = Lcnf_names.unset_symbol (G.compilation_unit t) in
    let make_array =
      Calls.runtime_c_call "caml_make_vect"
        [G.tagged_int t (G.lazy_count t); Simple.symbol unset]
    in
    B.create_static_let t
      [Bound_static.Pattern.block_like unset]
      [ Flambda.Static_const_or_code.create_static_const
          (Static_const.block Tag.Scannable.zero Immutable_unique Value_only
             [Simple.With_debuginfo.create (G.tagged_int t 0) Debuginfo.none])
      ]
      ~body:
        (Calls.bind_call t env "closed_terms" make_array ~body:(fun cells ->
             B.create_static_let t
               [ Bound_static.Pattern.block_like
                   (Lcnf_names.cells_symbol (G.compilation_unit t)) ]
               [B.static_block [cells]]
               ~body))

let create (t : G.t) env (program : L.t) ~module_symbol ~return_continuation
    ~function_code ~code ~erased_code =
  let translators = { function_code; code } in
  let roots = List.filter (fun (decl : L.decl) -> decl.is_root) program.decls in
  let hidden = defined_symbols t program.decls in
  let body =
    define_components t translators env (G.components t)
      ~constant_values:String_map.empty ~body:(fun ~constant_values ->
        define_module_block t ~module_symbol roots ~hidden ~constant_values
          ~body:(B.apply_cont return_continuation [Simple.symbol module_symbol]))
  in
  (* These must come after the translation of all code. *)
  let body =
    define_erased t ~erased_code
      ~body:(define_strings t ~body:(define_closed_terms t env ~body))
  in
  { body;
    module_block_size = List.length roots + List.length hidden;
    exported_symbols = hidden
  }

(* Lean only compiles a module if everything that its code refers to has code or
   is an external function. A declaration without code is therefore treated as
   an error, like the other problems. *)
let report_problems t (program : L.t) =
  let missing =
    List.map
      (fun name -> L.display_name name ^ ", for which Lean provided no code")
      program.missing
  in
  match missing @ G.unsupported t with
  | [] -> ()
  | _ :: _ as reasons ->
    if !Oxcaml_flags.lean_stub_missing_externs
    then
      List.iter
        (fun reason ->
          Location.alert ~kind:"lean_unsupported"
            (Location.in_file program.file)
            (Printf.sprintf
               "Lean module %s: unsupported; the program fails if it reaches \
                this code: %s"
               program.module_name reason))
        reasons
    else
      L.error
        "Cannot compile the Lean module %s:%s\n\
         With -lean-stub-missing-externs, the module compiles, and the program \
         fails if it reaches any of this code."
        program.module_name
        (String.concat "" (List.map (fun reason -> "\n  " ^ reason) reasons))

let required_globals (t : G.t) =
  let runtime =
    if G.runtime_used t
    then Compilation_unit.Set.singleton Lcnf_runtime.unit
    else Compilation_unit.Set.empty
  in
  let named_by_driver =
    List.map
      (Lcnf_names.imported_unit ~importer:(G.compilation_unit t))
      !Oxcaml_flags.lean_required_units
  in
  String_map.fold
    (fun _ (global : G.global) units ->
      match global with
      | Imported { closure_symbol = symbol; _ } | Constant { symbol; _ } ->
        Compilation_unit.Set.add (Symbol.compilation_unit symbol) units
      | Function _ | Inlined_constant _ | Lazy_constant _
      | Recomputed_constant _ | Runtime _ | External _ | Missing_extern _
      | Missing_declaration | Unsupported_global _ ->
        units)
    (G.globals t)
    (Compilation_unit.Set.union runtime
       (Compilation_unit.Set.of_list named_by_driver))
  |> Compilation_unit.Set.remove (G.compilation_unit t)
  |> Compilation_unit.Set.elements

let code_slot_offsets (t : G.t) =
  String_map.fold
    (fun _ (global : G.global) offsets ->
      match global with
      | Function { code_id; _ }
      | Lazy_constant { code_id; _ }
      | Recomputed_constant { code_id; _ } ->
        Code_id.Map.add code_id Slot_offsets.empty offsets
      | Imported _ | Constant _ | Inlined_constant _ | Runtime _ | External _
      | Missing_extern _ | Missing_declaration | Unsupported_global _ ->
        offsets)
    (G.globals t)
    (if G.erased_used t
     then Code_id.Map.singleton (G.erased_code_id t) Slot_offsets.empty
     else Code_id.Map.empty)

let body (t : t) = t.body

let module_block_size (t : t) = t.module_block_size

let exported_symbols (t : t) = t.exported_symbols
