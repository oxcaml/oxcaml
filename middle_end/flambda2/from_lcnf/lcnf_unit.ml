(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.5
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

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

module Acc = Lcnf_acc
module G = Lcnf_globals
module E = Lcnf_env
module B = Lcnf_build
module Calls = Lcnf_calls
module RE = Flambda2_simplify.Rebuilt_expr
module Name = Lcnf.Name

type t =
  { body : RE.t;
    module_block_size : int;
    exported_symbols : Symbol.t list
  }

type function_definition = Lcnf_expr.function_definition

type constant_body =
  | Compute of Lcnf.code
  (* The result of running an [IO] action. *)
  | Initialise of Name.t
  (* A constant that depends on itself through a function. It is computed when
     first used, by one of the functions defined with it (see
     [Lcnf_globals.Lazy_constant]). *)
  | Force of
      { index : int;
        ids : G.function_identifiers
      }

type constant_definition =
  { decl : Lcnf.decl;
    symbol : Symbol.t;
    body : constant_body
  }

(* The definitions required for a component. *)
type definition =
  | Functions of
      { recursive_group : Name.Set.t option;
        functions : function_definition list;
        forced : constant_definition list
            (* The constants that depend on themselves through [functions]. *)
      }
  | Constant_definition of constant_definition
  | Cyclic_constants of
      { constants : constant_definition list;
        recursive_group : Name.Set.t option;
        functions : function_definition list
      }
    (* Constants whose values depend on themselves in a way that is not
       supported, and the functions through which the dependency passes. This is
       the case if one of the constants is computed by an initialiser. *)
  | No_definition

let function_definition t (decl : Lcnf.decl) : function_definition option =
  match G.global_of_decl t decl, decl.body with
  | Function { ids; decl = _ }, Code body ->
    Some
      (Lcnf_expr.create_function_definition ~decl ~ids ~params:decl.params
         ~result:decl.result ~inline:decl.inline ~body ~cell:None)
  | Lazy_constant { index; ids; decl = _ }, (Once body | Code body) ->
    Some
      (Lcnf_expr.create_function_definition ~decl ~ids ~params:[]
         ~result:Tobject ~inline:decl.inline ~body
         ~cell:(Some (index, decl.result)))
  | Recomputed_constant { ids; decl = _ }, Once body ->
    Some
      (Lcnf_expr.create_function_definition ~decl ~ids ~params:[]
         ~result:decl.result ~inline:Always_inline ~body ~cell:None)
  | ( ( Function _ | Imported _ | Constant _ | Inlined_constant _
      | Lazy_constant _ | Recomputed_constant _ | Runtime _ | External _
      | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
      (Code _ | Once _ | Init _ | Import _ | Extern _ | Extern_unsupported _) )
    ->
    None

let constant_definition t (decl : Lcnf.decl) =
  match G.global_of_decl t decl, decl.body with
  | Constant { symbol; decl = _ }, Code body ->
    Some { decl; symbol; body = Compute body }
  | Constant { symbol; decl = _ }, Once body ->
    Some { decl; symbol; body = Compute body }
  | Constant { symbol; decl = _ }, Init action ->
    Some { decl; symbol; body = Initialise action }
  | Lazy_constant { index; ids; decl = _ }, Code _ ->
    let symbol = Lcnf_names.constant_symbol (G.compilation_unit t) decl.name in
    Some { decl; symbol; body = Force { index; ids } }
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
      Some
        (Name.Set.of_list
           (List.map (fun f -> (Lcnf_expr.decl f).name) functions))
    else None
  in
  let constants = List.filter_map (constant_definition t) decls in
  let forced, others =
    List.partition
      (fun (constant : constant_definition) ->
        match constant.body with
        | Force _ -> true
        | Compute _ | Initialise _ -> false)
      constants
  in
  match functions, others with
  | [], [] -> No_definition
  | _ :: _, [] -> Functions { recursive_group; functions; forced }
  | [], [constant] when not recursive -> Constant_definition constant
  | _, _ :: _ -> Cyclic_constants { constants; recursive_group; functions }

(* Functions *)

let static_code acc t ~recursive_group (f : function_definition) =
  ( Bound_static.Pattern.code (G.code_id (Lcnf_expr.ids f)),
    Flambda.Static_const_or_code.create_code
      (Lcnf_expr.function_code acc t ~recursive_group f) )

(* Each function has its own set of closures, with no environment. *)
let static_closure ids ~dbg =
  let code_id = G.code_id ids in
  let function_slot = G.function_slot ids in
  let closure_symbol = G.closure_symbol ids in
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

let define_functions acc t ~recursive_group functions ~body =
  match functions with
  | [] -> body
  | _ :: _ ->
    let patterns, consts =
      List.map (static_code acc t ~recursive_group) functions
      @ List.map
          (fun (f : function_definition) ->
            static_closure (Lcnf_expr.ids f)
              ~dbg:(G.decl_debuginfo t (Lcnf_expr.decl f)))
          functions
      |> List.split
    in
    B.create_static_let t patterns consts ~body

(* Constants *)

(* Runs the [IO] action declared as [name] when the module is initialised.
   [body] receives its result. If the action returns an error, the program
   terminates. *)
let run_io_action acc t env name ~(body : Simple.t -> RE.t) =
  match Calls.full_application acc t env name [Erased_arg] with
  | Call call ->
    Calls.bind_call acc t env "io_result" call ~body:(fun result ->
        Calls.bind_call acc t env "io_value"
          (Calls.runtime_helper_call t "oxcaml_run_init" [result])
          ~body)
  | Failing_application message ->
    Calls.fail_then acc t env message ~after:(body (G.tagged_int t 0))
  | Closure_value _ | Load_constant _ | Inline_value _ | Force_constant _
  | Unsupported_application _ ->
    Calls.unsupported_then acc t env
      "initialiser %a, which cannot be called as an IO action" Name.print name
      ~after:(body (G.tagged_int t 0))

(* A constant is computed when the module is initialised and stored (boxed if
   necessary) in a one-field block. [body] receives the stored value. *)
let define_constant acc t (env : E.t)
    ({ decl; symbol; body = constant_body } : constant_definition)
    ~(body : Simple.t -> RE.t) =
  let env = E.with_declaration env decl ~dbg:(G.decl_debuginfo t decl) in
  let hint = Name.encoded decl.name in
  let store value =
    B.create_static_let t
      [Bound_static.Pattern.block_like symbol]
      [B.static_block ~dbg:(E.dbg env) [value]]
      ~body:(body value)
  in
  (* [value] receives the environment of code that returns the value of the
     constant. *)
  let compute (value : E.t -> RE.t) =
    let cont = Continuation.create ~name:"constant" () in
    let var, param = B.fresh_param hint (Lcnf_types.kind_of_ty decl.result) in
    B.let_cont cont [param]
      ~handler:(B.bind_boxed t env decl.result (Simple.var var) ~body:store)
      ~body:
        (Lcnf_error.in_declaration decl (fun () ->
             value (E.with_return env cont decl.result)))
  in
  match constant_body with
  | Initialise action -> run_io_action acc t env action ~body:store
  | Compute constant_code ->
    compute (fun env -> Lcnf_expr.code acc t env constant_code)
  | Force { index; ids } ->
    (* The constant is used here for the first time. *)
    compute (fun env ->
        let force = Calls.force_call env decl.name ids in
        Calls.bind_forced acc t env hint ~index force ~body:(fun boxed ->
            B.bind_unboxed t env decl.result boxed ~body:(fun value ->
                B.apply_cont env (E.return_continuation env) [value])))

(* Placeholders for constants that cannot be computed, so that their symbols are
   still defined. *)
let define_placeholders t (constants : constant_definition list) ~body =
  let patterns, consts =
    List.map
      (fun (constant : constant_definition) ->
        ( Bound_static.Pattern.block_like constant.symbol,
          B.static_block
            ~dbg:(G.decl_debuginfo t constant.decl)
            [G.tagged_int t 0] ))
      constants
    |> List.split
  in
  B.create_static_let t patterns consts ~body

(* Defines the given constants, in order. [body] receives the values of the
   constants. *)
let rec define_constants acc t env constants ~constant_values
    ~(body : constant_values:Simple.t Name.Map.t -> RE.t) =
  match constants with
  | [] -> body ~constant_values
  | (constant : constant_definition) :: constants ->
    define_constant acc t env constant ~body:(fun value ->
        let constant_values =
          Name.Map.add constant.decl.name value constant_values
        in
        define_constants acc t env constants ~constant_values ~body)

(* Defines everything in the given components, in order. [body] receives the
   values of the constants. *)
let rec define_components acc t env components ~constant_values
    ~(body : constant_values:Simple.t Name.Map.t -> RE.t) =
  match components with
  | [] -> body ~constant_values
  | component :: components -> (
    let rest ~constant_values =
      define_components acc t env components ~constant_values ~body
    in
    match definition t component with
    | Functions { recursive_group; functions; forced } ->
      let body =
        define_constants acc t env forced ~constant_values ~body:rest
      in
      define_functions acc t ~recursive_group functions ~body
    | Constant_definition constant ->
      define_constants acc t env [constant] ~constant_values ~body:rest
    | Cyclic_constants { constants; recursive_group; functions } ->
      let names =
        List.map
          (fun (constant : constant_definition) -> constant.decl.name)
          constants
      in
      let constant_values =
        List.fold_left
          (fun values name -> Name.Map.add name (G.tagged_int t 0) values)
          constant_values names
      in
      Calls.unsupported_then acc t env
        "constants defined in terms of themselves: %a"
        (Format.pp_print_list
           ~pp_sep:(fun ppf () -> Format.pp_print_string ppf ", ")
           Name.print)
        names
        ~after:
          (define_placeholders t constants
             ~body:
               (define_functions acc t ~recursive_group functions
                  ~body:(rest ~constant_values)))
    | No_definition -> rest ~constant_values)

(* The module block and the string literals *)

(* The symbols defined by this unit that remain available to units compiled from
   other Lean modules, by being fields of the module block. *)
let defined_symbols t (decls : Lcnf.decl list) =
  List.filter_map
    (fun (decl : Lcnf.decl) ->
      match G.global_of_decl t decl, decl.body with
      | Function { ids; decl = _ }, (Code _ | Init _) ->
        Some (G.closure_symbol ids)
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

(* The module block. Its layout is described on [Lcnf_unit.module_block_size].
   [hidden] are the exported symbols. *)
let define_module_block t ~module_symbol (roots : Lcnf.decl list) ~hidden
    ~constant_values ~body =
  let closure name =
    match G.find_global t name with
    | Function { ids; decl = _ } -> Some (Simple.symbol (G.closure_symbol ids))
    | Imported _ | Constant _ | Inlined_constant _ | Lazy_constant _
    | Recomputed_constant _ | Runtime _ | External _ | Missing_extern _
    | Missing_declaration | Unsupported_global _ ->
      None
  in
  let field (decl : Lcnf.decl) =
    match G.global_of_decl t decl with
    | Function { ids; decl = _ } -> (
      if
        (* OxCaml code calls functions with boxed arguments only. Lean generates
           a boxed version of every function that takes or returns anything
           else. *)
        Lcnf.is_boxed_only decl
      then Simple.symbol (G.closure_symbol ids)
      else
        match Option.bind decl.boxed_version closure with
        | Some boxed -> boxed
        | None ->
          Lcnf_error.error ?loc:decl.loc (Root_without_boxed_version decl.name))
    | Constant _ | Lazy_constant _ -> (
      match Name.Map.find_opt decl.name constant_values with
      | Some value -> value
      | None -> Lcnf_error.error ?loc:decl.loc (Root_not_computed decl.name))
    | Imported _ | Inlined_constant _ | Recomputed_constant _ | Runtime _
    | External _ | Missing_extern _ | Missing_declaration | Unsupported_global _
      ->
      (* The exporter only marks as roots the declarations that have code or are
         computed by an initialiser. *)
      Lcnf_error.error ?loc:decl.loc (Root_without_code decl.name)
  in
  B.create_static_let t
    [Bound_static.Pattern.block_like module_symbol]
    [ B.static_block ~dbg:Debuginfo.none
        (List.map field roots @ List.map Simple.symbol hidden) ]
    ~body

(* String literals are static data defined ahead of everything else. *)
let define_strings acc t ~body =
  match Acc.strings acc with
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

(* The closure that represents erased values is defined ahead of everything
   else, if it is used. *)
let define_erased acc (t : G.t) ~body =
  if not (Acc.erased_used acc)
  then body
  else
    let ids = Acc.erased_ids acc in
    let closure_pattern, closure = static_closure ids ~dbg:Debuginfo.none in
    B.create_static_let t
      [Bound_static.Pattern.code (G.code_id ids); closure_pattern]
      [ Flambda.Static_const_or_code.create_code (Lcnf_expr.erased_code acc t);
        closure ]
      ~body

(* The closed terms that are computed when first used are stored in an array,
   which is created when the unit is initialised. Initially every element is the
   same marker block, which serves no other purpose. The array is mutable, so it
   cannot itself be static data. Instead, it is the field of a static block. *)
let define_closed_terms acc (t : G.t) env ~body =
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
        (Calls.bind_call acc t env "closed_terms" make_array ~body:(fun cells ->
             B.create_static_let t
               [ Bound_static.Pattern.block_like
                   (Lcnf_names.cells_symbol (G.compilation_unit t)) ]
               [B.static_block ~dbg:Debuginfo.none [cells]]
               ~body))

let create acc (t : G.t) env (program : Lcnf.t) ~module_symbol
    ~return_continuation =
  let roots =
    List.filter (fun (decl : Lcnf.decl) -> decl.is_root) program.decls
  in
  let hidden = defined_symbols t program.decls in
  let return_module_block =
    B.apply_cont env return_continuation [Simple.symbol module_symbol]
  in
  let body =
    define_components acc t env (G.components t) ~constant_values:Name.Map.empty
      ~body:(fun ~constant_values ->
        define_module_block t ~module_symbol roots ~hidden ~constant_values
          ~body:return_module_block)
  in
  (* These must come after the translation of all code, which records the string
     literals and whether erased values are used. *)
  let body =
    define_erased acc t
      ~body:(define_strings acc t ~body:(define_closed_terms acc t env ~body))
  in
  { body;
    module_block_size = List.length roots + List.length hidden;
    exported_symbols = hidden
  }

let body (t : t) = t.body

let module_block_size (t : t) = t.module_block_size

let exported_symbols (t : t) = t.exported_symbols
