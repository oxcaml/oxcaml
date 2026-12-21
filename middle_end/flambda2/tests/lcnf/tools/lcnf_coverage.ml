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

let usage =
  "usage: lean_test lcnf-coverage -runtime CMI -reader FILE LCNF...\n\n\
   Reports which constructs of LCNF, and which of the cases that the\n\
   translation to Flambda distinguishes for them, occur in the LCNF files of\n\
   the test modules. LCNF is a file, or a directory of files. CMI is the\n\
   compiled interface of the Lean runtime.\n\n\
   The report has two lists. The first counts the atoms of the files (the\n\
   heads of the forms and the attributes) and compares them with the atoms\n\
   named by the reader, whose source is FILE. The second counts cases of the\n\
   translation, which this command recognises in the same way as the\n\
   translation: by the target of a call, the shape of a constructor or of a\n\
   match, the type of a parameter, among other properties. Each line gives\n\
   the number of occurrences and the number of test modules that contain at\n\
   least one. The cases that no test module reaches are listed last."

module String_set = Set.Make (String)

(* The number of occurrences of something, and the number of test modules that
   contain at least one. *)
type tally =
  { mutable occurrences : int;
    mutable modules : int;
    (* The last module in which it occurred. The modules are read one after
       another. *)
    mutable last_module : string
  }

let count tallies ~module_ key =
  let tally =
    match Hashtbl.find_opt tallies key with
    | Some tally -> tally
    | None ->
      let tally = { occurrences = 0; modules = 0; last_module = "" } in
      Hashtbl.add tallies key tally;
      tally
  in
  tally.occurrences <- tally.occurrences + 1;
  if not (String.equal tally.last_module module_)
  then (
    tally.modules <- tally.modules + 1;
    tally.last_module <- module_)

let print_tally tallies ~note key =
  let tally = Hashtbl.find tallies key in
  Printf.printf "%8d %4d  %s%s\n" tally.occurrences tally.modules key note

(* The atoms that the reader names: those that it matches as [Atom "x"], or as
   the head of a form in an arm [| "x" -> ...]. *)
let reader_atoms file =
  let text = In_channel.with_open_text file In_channel.input_all in
  let matches regexp =
    let rec from start found =
      match Str.search_forward regexp text start with
      | (_ : int) ->
        from (Str.match_end ())
          (String_set.add (Str.matched_group 1 text) found)
      | exception Not_found -> found
    in
    from 0 String_set.empty
  in
  let atoms =
    String_set.union
      (matches (Str.regexp "Atom \"\\([^\"]+\\)\""))
      (matches (Str.regexp "^[ \t]*|[ \t]*\"\\([^\"]+\\)\"[ \t]*->"))
  in
  if String_set.is_empty atoms
  then
    Inputs.fail
      "%s: no atoms found; lean_test lcnf-coverage no longer reads the reader"
      file;
  atoms

let types : Lcnf.ty list =
  [ Object;
    Tobject;
    Tagged;
    Erased;
    Void;
    Uint8;
    Uint16;
    Uint32;
    Uint64;
    Usize;
    Float;
    Float32 ]

let type_name (ty : Lcnf.ty) =
  match ty with
  | Object -> "obj"
  | Tobject -> "tobj"
  | Tagged -> "tagged"
  | Erased -> "lcErased"
  | Void -> "lcVoid"
  | Uint8 -> "UInt8"
  | Uint16 -> "UInt16"
  | Uint32 -> "UInt32"
  | Uint64 -> "UInt64"
  | Usize -> "USize"
  | Float -> "Float"
  | Float32 -> "Float32"

let scalars = List.filter Lcnf.ty_is_scalar types

(* The types of the scalars that are not word-sized. *)
let small_scalars =
  List.filter
    (fun (ty : Lcnf.ty) ->
      match ty with
      | Usize -> false
      | Object | Tobject | Tagged | Erased | Void | Uint8 | Uint16 | Uint32
      | Uint64 | Float | Float32 ->
        true)
    scalars

(* How a closed term is compiled. *)
type closed_term =
  | Literal
  | Static
  | Computed

(* What a name refers to. *)
type global =
  | Module_function
  | Imported_function
  | Runtime_function
  | C_function
  | Module_constant
  | Imported_constant
  | Closed_term of closed_term
  | Unsupported_external
  | Missing_declaration
  | Unknown_declaration

let describe = function
  | Module_function -> "a function of the module"
  | Imported_function -> "an imported function"
  | Runtime_function -> "a function of the runtime"
  | C_function -> "a C function"
  | Module_constant -> "a constant of the module"
  | Imported_constant -> "an imported constant"
  | Closed_term Literal -> "a closed term that is a literal or the like"
  | Closed_term Static -> "a closed term that is static data"
  | Closed_term Computed -> "a closed term computed when first used"
  | Unsupported_external -> "an unsupported external"
  | Missing_declaration -> "a missing declaration"
  | Unknown_declaration -> "an unknown declaration"

let is_function = function
  | Module_function | Imported_function | Runtime_function | C_function -> true
  | Module_constant | Imported_constant | Closed_term _ | Unsupported_external
  | Missing_declaration | Unknown_declaration ->
    false

let functions =
  List.map describe
    [Module_function; Imported_function; Runtime_function; C_function]

(* The globals that are not functions. *)
let others =
  List.map describe
    [ Module_constant;
      Imported_constant;
      Closed_term Literal;
      Closed_term Static;
      Closed_term Computed;
      Unsupported_external;
      Missing_declaration;
      Unknown_declaration ]

(* The cases of the translation, in the order in which they are printed. *)
let cases =
  let each prefix = List.map (fun case -> prefix ^ case) in
  let of_types prefix types = each prefix (List.map type_name types) in
  List.concat
    [ each "declaration: "
        [ "function";
          "computed constant";
          "closed term";
          "closed term with parameters (unsupported)";
          "constant set by an initialiser";
          "function set by an initialiser";
          "imported function";
          "imported constant";
          "function of the runtime";
          "C function";
          "external constant";
          "unsupported external";
          "root";
          "root with unboxed parameters or result";
          "with a location";
          "without a location" ];
      of_types "parameter of type " types;
      of_types "result of type " types;
      of_types "let of type " types;
      of_types "join point parameter of type " types;
      ["join point without parameters"];
      each "constructor: "
        [ "immediate";
          "block of values";
          "block with USize fields";
          "block with other scalar fields";
          "block with only scalar fields" ];
      of_types "scalar field of type " small_scalars;
      each "literal: "
        [ "small nat";
          "big nat";
          "str";
          "u8";
          "u16";
          "u32";
          "u64";
          "usize";
          "bytes";
          "f64";
          "f32" ];
      [ "erased value";
        "erased argument";
        "application of a closure";
        "plain object" ];
      each "allocation: "
        [ "immediate constructor";
          "block of values";
          "block with scalar fields";
          "block with scalar fields, some not set";
          "block with boxing between the scalar fields" ];
      [ "scalar field set after the allocation";
        "scalar field set elsewhere (unsupported)";
        "oproj";
        "uproj";
        "sproj" ];
      of_types "sproj of type " small_scalars;
      of_types "box of type " scalars;
      of_types "unbox to type " scalars;
      List.concat_map
        (fun callee -> ["call of " ^ callee; "tail call of " ^ callee])
        functions;
      each "full application of " others;
      ["full application with the wrong number of arguments"];
      List.concat_map
        (fun callee ->
          ["closure of " ^ callee; "partial application of " ^ callee])
        (List.map describe
           [Module_function; Imported_function; Runtime_function]);
      each "partial application of "
        ([ "an imported function with unboxed parameters (unsupported)";
           "a function of the runtime with unboxed parameters (unsupported)";
           "a function of the runtime with erased parameters (unsupported)";
           "a C function (unsupported)" ]
        @ others);
      each "match: "
        [ "on a scalar";
          "on an object";
          "naming the type";
          "not naming the type";
          "with a default";
          "with one arm";
          "with a default on an unknown type (unsupported)" ];
      each "object told apart: "
        [ "immediate constructors only";
          "block constructors only";
          "immediate and block constructors" ];
      each "inline attribute: "
        [ "default";
          "inline";
          "noinline";
          "macro_inline";
          "inline_if_reduce";
          "always_inline" ];
      [ "unreachable code";
        "initialisation order given";
        "missing declaration listed" ] ]

(* A natural number that fits in an immediate: one below 2^62. *)
let is_small_nat digits =
  let length = String.length digits in
  length < 19
  || (length = 19 && String.compare digits "4611686018427387903" <= 0)

(* A test module that is being read. *)
type test_module =
  { (* Counts an occurrence of a case of the translation. *)
    hit : string -> unit;
    (* Records that a type occurs in the code. *)
    occurs : Lcnf.ty -> unit;
    runtime : Runtime_interface.t;
    decls : (string, Lcnf.decl) Hashtbl.t;
    missing : String_set.t;
    (* How the closed terms read so far are compiled. *)
    closed_terms : (string, closed_term) Hashtbl.t
  }

let find_decl m name = Hashtbl.find_opt m.decls (Lcnf.Name.encoded name)

let has_params (decl : Lcnf.decl) =
  match decl.params with [] -> false | _ :: _ -> true

let erased_arguments m arguments =
  List.iter
    (fun (argument : Lcnf.arg) ->
      match argument with Erased_arg -> m.hit "erased argument" | Var _ -> ())
    arguments

(* How a closed term with this code is compiled, as Lcnf_globals.closed_term
   decides. A closed term that comes later in the file counts as computed. *)
let closed_term m code =
  let rec bindings bound (code : Lcnf.code) =
    match code with
    | Let (binder, value, rest) -> bindings ((binder.var, value) :: bound) rest
    | Uset (_, _, _, rest) | Sset (_, _, _, rest) -> bindings bound rest
    | Jp _ | Jmp _ | Cases _ | Ret _ | Unreach -> bound, code
  in
  let bound, last = bindings [] code in
  let is_function name =
    match find_decl m name with
    | Some ({ body = Code _; _ } as callee) -> has_params callee
    | Some ({ body = Import _; _ } as callee) ->
      has_params callee && Lcnf.is_boxed_only callee
    | Some { body = Once _ | Extern _ | Init _ | Extern_unsupported _; _ }
    | None ->
      false
  in
  let is_atom (value : Lcnf.value) =
    match value with
    | Lit (Nat digits) -> is_small_nat digits
    | Lit (Str _ | U8 _ | U16 _ | U32 _ | U64 _ | Usize_lit _ | F64 _ | F32 _)
    | Erased_value ->
      true
    | Pap (name, []) -> is_function name
    | Mk (ctor, _) -> not (Lcnf.ctor_has_fields ctor)
    | Lit (Bytes _)
    | Pap (_, _ :: _)
    | Ap _ | Plain_object _ | Oproj _ | Uproj _ | Sproj _ | Fap _ | Box _
    | Unbox _ ->
      false
  in
  let is_static (value : Lcnf.value) =
    match value with
    | Mk _ | Plain_object _ | Box _ | Unbox _ -> true
    | Fap (name, []) -> (
      match Hashtbl.find_opt m.closed_terms (Lcnf.Name.encoded name) with
      | Some (Literal | Static) -> true
      | Some Computed | None -> false)
    | Lit _ | Erased_value | Pap _
    | Fap (_, _ :: _)
    | Ap _ | Oproj _ | Uproj _ | Sproj _ ->
      is_atom value
  in
  match last with
  | Ret var -> (
    let result =
      List.find_map
        (fun (bound, value) ->
          if Lcnf.Var.equal bound var then Some value else None)
        bound
    in
    match result with
    | Some value when is_atom value -> Literal
    | Some _ | None ->
      if List.for_all (fun (_, value) -> is_static value) bound
      then Static
      else Computed)
  | Let _ | Jp _ | Jmp _ | Cases _ | Unreach | Uset _ | Sset _ -> Computed

(* What a name refers to, as Lcnf_globals.make_global decides. *)
let global m name =
  match find_decl m name with
  | None ->
    if String_set.mem (Lcnf.Name.encoded name) m.missing
    then Missing_declaration
    else Unknown_declaration
  | Some decl -> (
    match decl.body, has_params decl with
    | Import _, true -> Imported_function
    | Import _, false -> Imported_constant
    | Code _, true -> Module_function
    | Code _, false -> Module_constant
    | Once _, false ->
      Closed_term (Hashtbl.find m.closed_terms (Lcnf.Name.encoded decl.name))
    | Init _, false -> Module_constant
    | Extern { c_name; lean_library = _ }, true ->
      if Runtime_interface.defines m.runtime c_name
      then Runtime_function
      else C_function
    | (Once _ | Init _), true | Extern _, false | Extern_unsupported _, _ ->
      Unsupported_external)

let full_application m name arguments ~is_tail =
  let global = global m name in
  erased_arguments m arguments;
  let wrong_arity =
    match find_decl m name with
    | Some decl -> List.compare_lengths arguments decl.params <> 0
    | None -> false
  in
  m.hit
    (if wrong_arity
     then "full application with the wrong number of arguments"
     else if is_function global
     then (if is_tail then "tail call of " else "call of ") ^ describe global
     else "full application of " ^ describe global)

let partial_application m name arguments =
  let global = global m name in
  erased_arguments m arguments;
  let unboxed, erased =
    match find_decl m name with
    | Some decl ->
      ( not (Lcnf.is_boxed_only decl),
        List.exists
          (fun (param : Lcnf.binder) ->
            match param.ty with
            | Erased -> true
            | Object | Tobject | Tagged | Void | Uint8 | Uint16 | Uint32
            | Uint64 | Usize | Float | Float32 ->
              false)
          decl.params )
    | None -> false, false
  in
  let unsupported =
    match global with
    | Imported_function ->
      if unboxed then Some " with unboxed parameters (unsupported)" else None
    | Runtime_function ->
      if unboxed
      then Some " with unboxed parameters (unsupported)"
      else if erased
      then Some " with erased parameters (unsupported)"
      else None
    | C_function -> Some " (unsupported)"
    | Module_function | Module_constant | Imported_constant | Closed_term _
    | Unsupported_external | Missing_declaration | Unknown_declaration ->
      None
  in
  m.hit
    (match unsupported, arguments with
    | None, [] when is_function global -> "closure of " ^ describe global
    | None, _ -> "partial application of " ^ describe global
    | Some unsupported, _ ->
      "partial application of " ^ describe global ^ unsupported)

(* The tests that Lcnf_match.dispatch makes on an object for these
   constructors. *)
let told_apart m (ctors : Lcnf.ctor list) =
  let blocks, immediates = List.partition Lcnf.ctor_has_fields ctors in
  match blocks, immediates with
  | [], [] -> ()
  | _ :: _, [] -> m.hit "object told apart: block constructors only"
  | [], _ :: _ -> m.hit "object told apart: immediate constructors only"
  | _ :: _, _ :: _ ->
    m.hit "object told apart: immediate and block constructors"

(* The instructions that follow the allocation of the block [block], which has
   scalar fields, and set them, as Lcnf_expr.split_scalar_initialisation finds
   them: the number of fields set, and whether a literal or a boxing is bound
   before one of them. *)
let scalar_initialisation block code =
  let rec scan ~set ~bound ~between (code : Lcnf.code) =
    match code with
    | (Uset (var, _, _, rest) | Sset (var, _, _, rest))
      when Lcnf.Var.equal var block ->
      scan ~set:(set + 1) ~bound ~between:(between || bound) rest
    | Let (_, (Lit _ | Box _ | Unbox _), rest) ->
      scan ~set ~bound:true ~between rest
    | Let
        ( _,
          ( Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
          | Sproj _ | Fap _ | Pap _ ),
          _ )
    | Uset _ | Sset _ | Jp _ | Jmp _ | Cases _ | Ret _ | Unreach ->
      set, between
  in
  scan ~set:0 ~bound:false ~between:false code

let allocation m block (ctor : Lcnf.ctor) rest =
  if not (Lcnf.ctor_has_fields ctor)
  then m.hit "allocation: immediate constructor"
  else if not (Lcnf.ctor_has_scalars ctor)
  then m.hit "allocation: block of values"
  else (
    m.hit "allocation: block with scalar fields";
    let set, between = scalar_initialisation block rest in
    if set < ctor.usize + List.length ctor.scalars
    then m.hit "allocation: block with scalar fields, some not set";
    if between
    then m.hit "allocation: block with boxing between the scalar fields")

let is_scalar types var =
  match Hashtbl.find_opt types (Lcnf.Var.to_int var) with
  | Some ty -> Lcnf.ty_is_scalar ty
  | None -> false

(* The value bound to [binder], before the code [rest]. *)
let value m (binder : Lcnf.binder) (value : Lcnf.value) rest =
  match value with
  | Lit literal ->
    m.hit
      ("literal: "
      ^
      match literal with
      | Nat digits -> if is_small_nat digits then "small nat" else "big nat"
      | Str _ -> "str"
      | Bytes _ -> "bytes"
      | U8 _ -> "u8"
      | U16 _ -> "u16"
      | U32 _ -> "u32"
      | U64 _ -> "u64"
      | Usize_lit _ -> "usize"
      | F64 _ -> "f64"
      | F32 _ -> "f32")
  | Erased_value -> m.hit "erased value"
  | Ap (_, arguments) ->
    m.hit "application of a closure";
    erased_arguments m arguments
  | Mk (ctor, arguments) ->
    erased_arguments m arguments;
    allocation m binder.var ctor rest
  | Plain_object _ -> m.hit "plain object"
  | Oproj _ -> m.hit "oproj"
  | Uproj _ -> m.hit "uproj"
  | Sproj _ ->
    m.hit "sproj";
    m.hit ("sproj of type " ^ type_name binder.ty)
  | Fap (name, arguments) ->
    let is_tail =
      match (rest : Lcnf.code) with
      | Ret var -> Lcnf.Var.equal var binder.var
      | Let _ | Jp _ | Jmp _ | Cases _ | Unreach | Uset _ | Sset _ -> false
    in
    full_application m name arguments ~is_tail
  | Pap (name, arguments) -> partial_application m name arguments
  | Box (ty, _) -> m.hit ("box of type " ^ type_name ty)
  | Unbox _ -> m.hit ("unbox to type " ^ type_name binder.ty)

let matching m ~types var (inductive : Lcnf.inductive option) alternatives =
  m.hit
    (match inductive with
    | Some _ -> "match: naming the type"
    | None -> "match: not naming the type");
  let is_scalar = is_scalar types var in
  m.hit (if is_scalar then "match: on a scalar" else "match: on an object");
  let arms =
    List.filter_map
      (fun (alternative : Lcnf.alt) ->
        match alternative with Alt (ctor, _) -> Some ctor | Default _ -> None)
      alternatives
  in
  let has_default = List.compare_lengths arms alternatives < 0 in
  if has_default then m.hit "match: with a default";
  (* With a default, the match tells apart all the constructors of the type. *)
  let arms =
    if not has_default
    then Some arms
    else
      match inductive with
      | Some { ctors = _ :: _ as ctors; _ } -> Some ctors
      | Some { ctors = []; _ } | None -> None
  in
  match arms with
  | None -> m.hit "match: with a default on an unknown type (unsupported)"
  | Some arms ->
    (match arms with [_] -> m.hit "match: with one arm" | [] | _ :: _ -> ());
    if not is_scalar then told_apart m arms

(* [initialising] is the block whose scalar fields the next instructions may
   set: the block that the last allocation created, if it has scalar fields and
   only literals and boxings have been bound since. *)
let rec code m ~types ~initialising (instructions : Lcnf.code) =
  let bind (binder : Lcnf.binder) what =
    m.occurs binder.ty;
    Hashtbl.replace types (Lcnf.Var.to_int binder.var) binder.ty;
    m.hit (what ^ " of type " ^ type_name binder.ty)
  in
  match instructions with
  | Let (binder, bound, rest) ->
    bind binder "let";
    value m binder bound rest;
    let initialising =
      match bound with
      | Mk (ctor, _) ->
        if Lcnf.ctor_has_scalars ctor then Some binder.var else None
      | Lit _ | Box _ | Unbox _ -> initialising
      | Erased_value | Ap _ | Plain_object _ | Oproj _ | Uproj _ | Sproj _
      | Fap _ | Pap _ ->
        None
    in
    code m ~types ~initialising rest
  | Uset (block, _, _, rest) | Sset (block, _, _, rest) ->
    let initialising =
      match initialising with
      | Some allocated when Lcnf.Var.equal allocated block -> initialising
      | Some _ | None -> None
    in
    m.hit
      (match initialising with
      | Some _ -> "scalar field set after the allocation"
      | None -> "scalar field set elsewhere (unsupported)");
    code m ~types ~initialising rest
  | Jp (_, params, body, rest) ->
    (match params with
    | [] -> m.hit "join point without parameters"
    | _ :: _ -> ());
    List.iter (fun param -> bind param "join point parameter") params;
    code m ~types ~initialising:None body;
    code m ~types ~initialising:None rest
  | Jmp (_, arguments) -> erased_arguments m arguments
  | Cases (var, inductive, alternatives) ->
    matching m ~types var inductive alternatives;
    List.iter
      (fun (alternative : Lcnf.alt) ->
        match alternative with
        | Alt (_, arm) | Default arm -> code m ~types ~initialising:None arm)
      alternatives
  | Ret _ -> ()
  | Unreach -> m.hit "unreachable code"

let constructor m (ctor : Lcnf.ctor) =
  List.iter
    (fun (_, ty) ->
      m.occurs ty;
      m.hit ("scalar field of type " ^ type_name ty))
    ctor.scalars;
  m.hit
    ("constructor: "
    ^
    if not (Lcnf.ctor_has_fields ctor)
    then "immediate"
    else if not (Lcnf.ctor_has_scalars ctor)
    then "block of values"
    else if ctor.size = 0
    then "block with only scalar fields"
    else if ctor.usize > 0
    then "block with USize fields"
    else "block with other scalar fields")

let declaration m (decl : Lcnf.decl) =
  let params = has_params decl in
  m.hit
    ("declaration: "
    ^
    match decl.body with
    | Code _ -> if params then "function" else "computed constant"
    | Once _ ->
      if params
      then "closed term with parameters (unsupported)"
      else "closed term"
    | Init _ ->
      if params
      then "function set by an initialiser"
      else "constant set by an initialiser"
    | Import _ -> if params then "imported function" else "imported constant"
    | Extern { c_name; lean_library = _ } ->
      if not params
      then "external constant"
      else if Runtime_interface.defines m.runtime c_name
      then "function of the runtime"
      else "C function"
    | Extern_unsupported _ -> "unsupported external");
  m.hit
    ("inline attribute: "
    ^
    match decl.inline with
    | Default_inline -> "default"
    | Inline -> "inline"
    | Noinline -> "noinline"
    | Macro_inline -> "macro_inline"
    | Inline_if_reduce -> "inline_if_reduce"
    | Always_inline -> "always_inline");
  m.hit
    (match decl.loc with
    | Some _ -> "declaration: with a location"
    | None -> "declaration: without a location");
  (* A declaration that the module defines, with its code if it has any. *)
  let defined body =
    if decl.is_root
    then (
      m.hit "declaration: root";
      if not (Lcnf.is_boxed_only decl)
      then m.hit "declaration: root with unboxed parameters or result");
    let types = Hashtbl.create 64 in
    List.iter
      (fun (param : Lcnf.binder) ->
        m.occurs param.ty;
        Hashtbl.replace types (Lcnf.Var.to_int param.var) param.ty;
        m.hit ("parameter of type " ^ type_name param.ty))
      decl.params;
    m.occurs decl.result;
    m.hit ("result of type " ^ type_name decl.result);
    Option.iter (code m ~types ~initialising:None) body
  in
  match decl.body with
  | Code body | Once body -> defined (Some body)
  | Init _ -> defined None
  | Import _ | Extern _ | Extern_unsupported _ -> ()

(* Counts the atoms of the s-expressions, apart from the numbers. The stack used
   does not grow with the nesting depth of the s-expressions. *)
let rec atoms ~count = function
  | [] -> ()
  | (sexp : Lcnf_sexp.t) :: rest -> (
    match sexp.form with
    | Atom atom ->
      if not (String.for_all (function '0' .. '9' -> true | _ -> false) atom)
      then count atom;
      atoms ~count rest
    | String _ -> atoms ~count rest
    | List items -> atoms ~count (items @ rest))

let run arguments =
  let runtime = ref None in
  let reader = ref None in
  let rec options = function
    | "-runtime" :: file :: rest ->
      runtime := Some file;
      options rest
    | "-reader" :: file :: rest ->
      reader := Some file;
      options rest
    | files -> files
  in
  let files = Inputs.lcnf_files (options arguments) in
  let required option = Inputs.required ~usage !option in
  let runtime = Runtime_interface.read (required runtime) in
  let reader_atoms = reader_atoms (required reader) in
  if List.is_empty files then Inputs.fail "%s" usage;
  let atom_tallies = Hashtbl.create 64 in
  let case_tallies = Hashtbl.create 256 in
  let types_seen = Hashtbl.create 16 in
  List.iter
    (fun file ->
      let text = In_channel.with_open_bin file In_channel.input_all in
      atoms ~count:(count atom_tallies ~module_:file) (Lcnf_sexp.parse text);
      let lcnf = Inputs.read_unit file in
      let missing = List.map Lcnf.Name.encoded lcnf.missing in
      let m =
        { hit = count case_tallies ~module_:file;
          occurs = (fun ty -> Hashtbl.replace types_seen ty ());
          runtime;
          decls = Hashtbl.create 1024;
          missing = String_set.of_list missing;
          closed_terms = Hashtbl.create 256
        }
      in
      List.iter
        (fun (decl : Lcnf.decl) ->
          Hashtbl.replace m.decls (Lcnf.Name.encoded decl.name) decl)
        lcnf.decls;
      List.iter
        (fun (inductive : Lcnf.inductive) ->
          List.iter (constructor m) inductive.ctors)
        lcnf.inductives;
      List.iter
        (fun (_ : Lcnf.Name.t) -> m.hit "missing declaration listed")
        lcnf.missing;
      (match lcnf.init_order with
      | [] -> ()
      | _ :: _ -> m.hit "initialisation order given");
      List.iter
        (fun (decl : Lcnf.decl) ->
          match decl.body, decl.params with
          | Once body, [] ->
            Hashtbl.replace m.closed_terms
              (Lcnf.Name.encoded decl.name)
              (closed_term m body)
          | Once _, _ :: _
          | (Code _ | Extern _ | Init _ | Import _ | Extern_unsupported _), _ ->
            ())
        lcnf.decls;
      List.iter (declaration m) lcnf.decls)
    files;
  Printf.printf "Test modules: %d\n\nAtoms:\n" (List.length files);
  List.iter
    (fun atom ->
      let note =
        if String_set.mem atom reader_atoms
        then ""
        else "  (not named by the reader)"
      in
      print_tally atom_tallies ~note atom)
    (List.sort String.compare (List.of_seq (Hashtbl.to_seq_keys atom_tallies)));
  let listed names = String.concat " " names in
  Printf.printf "Named by the reader, in no test module: %s\n"
    (listed
       (List.filter
          (fun atom -> not (Hashtbl.mem atom_tallies atom))
          (String_set.elements reader_atoms)));
  Printf.printf "Types that the reader knows, in no test module: %s\n"
    (listed
       (List.sort String.compare
          (List.filter_map
             (fun ty ->
               if Hashtbl.mem types_seen ty then None else Some (type_name ty))
             types)));
  print_string "\nCases of the translation:\n";
  let reached, unreached = List.partition (Hashtbl.mem case_tallies) cases in
  (* A case that is counted and is not in the list is an error in this file. It
     is printed after the others. *)
  let unlisted =
    List.sort String.compare
      (List.filter
         (fun case -> not (List.mem case cases))
         (List.of_seq (Hashtbl.to_seq_keys case_tallies)))
  in
  let reached = reached @ unlisted in
  List.iter (print_tally case_tallies ~note:"") reached;
  Printf.printf "\nReached: %d of %d. In no test module:\n"
    (List.length reached)
    (List.length reached + List.length unreached);
  List.iter (Printf.printf "  %s\n") unreached
