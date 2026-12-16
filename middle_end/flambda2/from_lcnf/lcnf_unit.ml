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
    body : L.code
  }

type constant_body =
  | Compute of L.code
  | Initialise of string  (** The result of running an [IO] action. *)

type constant_definition =
  { decl : L.decl;
    symbol : Symbol.t;
    body : constant_body
  }

(** What has to be defined for a component. *)
type definition =
  | Functions of
      { recursive_group : string list option;
        functions : function_definition list
      }
  | Constant_definition of constant_definition
  | Cyclic_constants of
      { constants : constant_definition list;
        recursive_group : string list option;
        functions : function_definition list
      }
      (** Constants whose values depend on themselves, and the functions through
          which they do. *)
  | No_definition

let function_definition t (decl : L.decl) =
  match G.global_of_decl t decl, decl.body with
  | Function { code_id; function_slot; closure_symbol; decl = _ }, Code body ->
    Some { decl; code_id; function_slot; closure_symbol; body }
  | ( ( Function _ | Imported _ | Constant _ | Runtime _ | External _
      | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
      (Code _ | Init _ | Import _ | Extern _ | Extern_unsupported _) ) ->
    None

let constant_definition t (decl : L.decl) =
  match G.global_of_decl t decl, decl.body with
  | Constant { symbol; decl = _ }, Code body ->
    Some { decl; symbol; body = Compute body }
  | Constant { symbol; decl = _ }, Init action ->
    Some { decl; symbol; body = Initialise action }
  | ( ( Function _ | Imported _ | Constant _ | Runtime _ | External _
      | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
      (Code _ | Init _ | Import _ | Extern _ | Extern_unsupported _) ) ->
    None

let definition t ({ recursive; decls } : Lcnf_dependencies.component) =
  let functions = List.filter_map (function_definition t) decls in
  let recursive_group =
    if recursive
    then
      Some (List.map (fun (f : function_definition) -> f.decl.name) functions)
    else None
  in
  match functions, List.filter_map (constant_definition t) decls with
  | [], [] -> No_definition
  | _ :: _, [] -> Functions { recursive_group; functions }
  | [], [constant] when not recursive -> Constant_definition constant
  | _, (_ :: _ as constants) ->
    Cyclic_constants { constants; recursive_group; functions }

(* Functions *)

let static_code translators ~recursive_group (f : function_definition) =
  ( Bound_static.Pattern.code f.code_id,
    Flambda.Static_const_or_code.create_code
      (translators.function_code ~recursive_group f.decl f.code_id f.body) )

(** Each function gets a set of closures of its own, with no environment. *)
let static_closure t (f : function_definition) =
  let function_decls =
    Function_declarations.create
      (Function_slot.Lmap.singleton f.function_slot
         (Function_declarations.Code_id
            { code_id = f.code_id; only_full_applications = false }))
  in
  ( Bound_static.Pattern.set_of_closures
      (Function_slot.Lmap.singleton f.function_slot f.closure_symbol),
    Flambda.Static_const_or_code.create_static_const
      (Static_const.set_of_closures
         (Set_of_closures.create ~value_slots:Value_slot.Map.empty
            ~dbg:(B.decl_debuginfo t f.decl)
            function_decls)) )

let define_functions t translators ~recursive_group functions ~body =
  match functions with
  | [] -> body
  | _ :: _ ->
    let patterns, consts =
      List.map (static_code translators ~recursive_group) functions
      @ List.map (static_closure t) functions
      |> List.split
    in
    B.create_static_let t patterns consts ~body

(* Constants *)

(** Runs the [IO] action declared as [name], when the module is initialised.
    [body] receives its result; an error ends the program. *)
let run_io_action t env name ~(body : Simple.t -> RE.t) =
  match Calls.full_application t env name [Erased_arg] with
  | Call call ->
    Calls.bind_call t env "io_result" call ~body:(fun result ->
        Calls.bind_call t env "io_value"
          (Calls.runtime_helper_call "oxcaml_run_init" [result])
          ~body)
  | Failing_application message ->
    Calls.fail_then t env message ~after:(body (G.tagged_int t 0))
  | Closure_value _ | Load_constant _ | Unsupported_application _ ->
    Calls.unsupported_then t env "initialiser %s" name
      ~after:(body (G.tagged_int t 0))

(** Every domain can reach a constant, so the runtime is told of each one that
    is an object when it has been computed, as Lean's initialisers call
    [oxcaml_mark_persistent]: it marks the arrays, references and so on that the
    constant refers to as shared. (The result of an [initialize] action is
    handled by [oxcaml_run_init].) [body] receives the constant. *)
let mark_persistent t env (ty : L.ty) value ~(body : Simple.t -> RE.t) =
  match ty with
  | Object | Tobject ->
    Calls.bind_call t env "persistent"
      (Calls.runtime_helper_call "oxcaml_mark_persistent" [value])
      ~body
  | Tagged | Erased | Void | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float
  | Float32 ->
    body value

(** A constant is computed when the module is initialised and stored (boxed if
    necessary) in a one-field block. [body] receives the stored value. *)
let define_constant t translators (env : E.t)
    ({ decl; symbol; body = constant_body } : constant_definition)
    ~(body : Simple.t -> RE.t) =
  let env =
    { env with dbg = B.decl_debuginfo t decl; return_ty = decl.result }
  in
  let store value =
    B.create_static_let t
      [Bound_static.Pattern.block_like symbol]
      [B.static_block [value]]
      ~body:(body value)
  in
  match constant_body with
  | Initialise action -> run_io_action t env action ~body:store
  | Compute constant_code ->
    let cont = Continuation.create ~name:"constant" () in
    let var, param =
      B.fresh_param decl.name (Lcnf_types.kind_of_ty decl.result)
    in
    let share value = mark_persistent t env decl.result value ~body:store in
    B.let_cont cont [param]
      ~handler:(B.bind_boxed t env decl.result (Simple.var var) ~body:share)
      ~body:
        (translators.code { env with return_continuation = cont } constant_code)

(** Stand-ins for constants that cannot be computed, so that their symbols are
    defined. *)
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

(** Defines everything in the given components, in order; [body] receives the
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
    | Functions { recursive_group; functions } ->
      define_functions t translators ~recursive_group functions
        ~body:(rest ~constant_values)
    | Constant_definition constant ->
      define_constant t translators env constant ~body:(fun value ->
          let constant_values =
            String_map.add constant.decl.name value constant_values
          in
          rest ~constant_values)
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

(** The things defined by this unit, which stay available to units compiled from
    other Lean modules by being fields of the module block. *)
let defined_symbols t (decls : L.decl list) =
  List.filter_map
    (fun (decl : L.decl) ->
      match G.global_of_decl t decl, decl.body with
      | Function { closure_symbol; _ }, (Code _ | Init _) -> Some closure_symbol
      | Constant { symbol; _ }, (Code _ | Init _) -> Some symbol
      | ( ( Function _ | Imported _ | Constant _ | Runtime _ | External _
          | Missing_extern _ | Missing_declaration | Unsupported_global _ ),
          (Code _ | Init _ | Import _ | Extern _ | Extern_unsupported _) ) ->
        None)
    decls

(** The module block has one field for each root declaration, as the unit's
    interface says, followed by [hidden] fields. *)
let define_module_block t ~module_symbol (roots : L.decl list) ~hidden
    ~constant_values ~body =
  let closure name =
    match G.find_global t name with
    | Some (Function { closure_symbol; _ }) ->
      Some (Simple.symbol closure_symbol)
    | Some
        ( Imported _ | Constant _ | Runtime _ | External _ | Missing_extern _
        | Missing_declaration | Unsupported_global _ )
    | None ->
      None
  in
  let field (decl : L.decl) =
    match G.global_of_decl t decl with
    | Function { closure_symbol; _ } -> (
      if
        (* OxCaml code calls functions with boxed arguments only. Lean makes a
           boxed version of every function that takes or returns anything
           else. *)
        Lcnf_types.is_boxed_only decl
      then Simple.symbol closure_symbol
      else
        match closure (decl.name ^ "._boxed") with
        | Some boxed -> boxed
        | None ->
          L.error "malformed LCNF: the root %s has no boxed version" decl.name)
    | Constant _ -> (
      match String_map.find_opt decl.name constant_values with
      | Some value -> value
      | None ->
        L.error "malformed LCNF: the root %s is not defined by this unit"
          decl.name)
    | Imported _ | Runtime _ | External _ | Missing_extern _
    | Missing_declaration | Unsupported_global _ ->
      (* The exporter only makes roots of declarations that have code or are
         computed by an initialiser. *)
      L.error "malformed LCNF: the root %s has no value in this unit" decl.name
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

(** The closure that stands for erased values is defined, when it is used, ahead
    of everything else. *)
let define_erased (t : G.t) ~erased_code ~body =
  if not t.erased_used
  then body
  else
    let { G.erased_code_id; erased_function_slot; erased_symbol } = t.erased in
    let function_decls =
      Function_declarations.create
        (Function_slot.Lmap.singleton erased_function_slot
           (Function_declarations.Code_id
              { code_id = erased_code_id; only_full_applications = false }))
    in
    B.create_static_let t
      [ Bound_static.Pattern.code erased_code_id;
        Bound_static.Pattern.set_of_closures
          (Function_slot.Lmap.singleton erased_function_slot erased_symbol) ]
      [ Flambda.Static_const_or_code.create_code (erased_code ());
        Flambda.Static_const_or_code.create_static_const
          (Static_const.set_of_closures
             (Set_of_closures.create ~value_slots:Value_slot.Map.empty
                ~dbg:Debuginfo.none function_decls)) ]
      ~body

let create t env (program : L.t) ~module_symbol ~return_continuation
    ~function_code ~code ~erased_code =
  let translators = { function_code; code } in
  let roots = List.filter (fun (decl : L.decl) -> decl.is_root) program.decls in
  let hidden = defined_symbols t program.decls in
  let body =
    define_components t translators env
      (Lcnf_dependencies.components program.decls ~init_order:program.init_order)
      ~constant_values:String_map.empty ~body:(fun ~constant_values ->
        define_module_block t ~module_symbol roots ~hidden ~constant_values
          ~body:(B.apply_cont return_continuation [Simple.symbol module_symbol]))
  in
  (* These must come after the translation of all code. *)
  let body = define_erased t ~erased_code ~body:(define_strings t ~body) in
  { body;
    module_block_size = List.length roots + List.length hidden;
    exported_symbols = hidden
  }

(* Lean compiles a module only if everything its code refers to has code or is
   an external function, so a declaration without code is an error like the
   others. *)
let report_problems t (program : L.t) =
  let missing =
    List.map
      (fun name -> "the declaration " ^ name ^ ", which Lean gave no code for")
      program.missing
  in
  match missing @ G.unsupported t with
  | [] -> ()
  | _ :: _ as reasons ->
    if !Oxcaml_flags.lean_stub_missing_externs
    then
      List.iter
        (fun reason ->
          Format.eprintf "LCNF: unsupported, fails if reached: %s@." reason)
        reasons
    else
      L.error
        "this Lean code cannot be compiled (with -lean-stub-missing-externs it \
         is, and fails if what is listed here is reached):%s"
        (String.concat "" (List.map (fun reason -> "\n  " ^ reason) reasons))

let required_globals (t : G.t) =
  let runtime =
    if t.runtime_used
    then Compilation_unit.Set.singleton Lcnf_runtime.unit
    else Compilation_unit.Set.empty
  in
  String_map.fold
    (fun _ (global : G.global) units ->
      match global with
      | Imported { closure_symbol = symbol; _ } | Constant { symbol; _ } ->
        Compilation_unit.Set.add (Symbol.compilation_unit symbol) units
      | Function _ | Runtime _ | External _ | Missing_extern _
      | Missing_declaration | Unsupported_global _ ->
        units)
    t.globals runtime
  |> Compilation_unit.Set.remove t.compilation_unit
  |> Compilation_unit.Set.elements

let code_slot_offsets (t : G.t) =
  String_map.fold
    (fun _ (global : G.global) offsets ->
      match global with
      | Function { code_id; _ } ->
        Code_id.Map.add code_id Slot_offsets.empty offsets
      | Imported _ | Constant _ | Runtime _ | External _ | Missing_extern _
      | Missing_declaration | Unsupported_global _ ->
        offsets)
    t.globals
    (if t.erased_used
     then Code_id.Map.singleton t.erased.erased_code_id Slot_offsets.empty
     else Code_id.Map.empty)
