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

(*= OxCaml-Written-By: ai:fable-5.2, ai:opus-5.6
    OxCaml-Review-Status: ai:astra-6.3:high, ai:fable-5.2:xhigh *)

type error =
  | Description_not_found of {
      module_name : string;
      unit : string;
      type_name : string;
    }
  | Type_not_described of {
      module_name : string;
      unit : string;
      type_name : string;
    }
  | Other_unit of { file : string; module_name : string; unit : string }
  | Other_module of { file : string; found : string; expected : string }

exception Error of error

(* Lean names *)

let component_text (Str text | Num text : Lcnf_interface.component) = text

let equal_name =
  List.equal
    (fun (c1 : Lcnf_interface.component) (c2 : Lcnf_interface.component) ->
      match (c1, c2) with
      | Str text1, Str text2 | Num text1, Num text2 -> String.equal text1 text2
      | Str _, Num _ | Num _, Str _ -> false)

(* The name as Lean prints it without quoting its components. *)
let display (name : Lcnf_interface.name) =
  match name with
  | [] -> "[anonymous]"
  | _ :: _ -> String.concat "." (List.map component_text name)

(* The name without the scopes that a macro gave it: [Name.eraseMacroScopes]
   in Lean. A name has macro scopes if its last component that is not a number
   is [_hyg], and they start at the component [_@]. *)
let erase_macro_scopes (name : Lcnf_interface.name) =
  let rec has_scopes : Lcnf_interface.name -> bool = function
    | Str last :: _ -> String.equal last "_hyg"
    | Num _ :: rest -> has_scopes rest
    | [] -> false
  in
  let rec erase : Lcnf_interface.name -> Lcnf_interface.name = function
    | Str "_@" :: rest -> List.rev rest
    | (Str _ | Num _) :: rest -> erase rest
    | [] -> []
  in
  let reversed = List.rev name in
  if has_scopes reversed then erase reversed else name

(* The characters of a string, which is in UTF-8. *)
let code_points text =
  let rec decode i decoded =
    if i >= String.length text then List.rev decoded
    else
      let d = String.get_utf_8_uchar text i in
      decode
        (i + Uchar.utf_decode_length d)
        (Uchar.utf_decode_uchar d :: decoded)
  in
  decode 0 []

(* The character if it is an ASCII character. Lean's predicates on characters
   ([Char.isUpper], [Char.isAlphanum] and so on) only hold for ASCII
   characters. *)
let ascii c = if Uchar.is_char c then Some (Uchar.to_char c) else None

(* The name as Lean writes it in the name of a C function: [Name.mangle] in
   Lean, with an empty prefix. *)
let mangle (name : Lcnf_interface.name) =
  let mangle_component text =
    let buf = Buffer.create (String.length text) in
    List.iter
      (fun c ->
        match ascii c with
        | Some (('A' .. 'Z' | 'a' .. 'z' | '0' .. '9') as c) ->
            Buffer.add_char buf c
        | Some '_' -> Buffer.add_string buf "__"
        | Some _ | None ->
            let code = Uchar.to_int c in
            if code < 0x100 then Printf.bprintf buf "_x%02x" code
            else if code < 0x10000 then Printf.bprintf buf "_u%04x" code
            else Printf.bprintf buf "_U%08x" code)
      (code_points text);
    Buffer.contents buf
  in
  (* Whether the mangled component [m] could be read, from position [i], as
     the end of an escape of the component before it. *)
  let rec is_ambiguous m i =
    let is_hex count =
      String.length m >= i + 1 + count
      && String.for_all
           (function '0' .. '9' | 'a' .. 'f' -> true | _ -> false)
           (String.sub m (i + 1) count)
    in
    if i >= String.length m then true
    else
      match m.[i] with
      | '_' -> is_ambiguous m (i + 1)
      | 'x' -> is_hex 2
      | 'u' -> is_hex 4
      | 'U' -> is_hex 8
      | '0' .. '9' -> true
      | _ -> false
  in
  (* The components are in reverse order. *)
  let rec mangle_reversed : Lcnf_interface.name -> string = function
    | [] -> ""
    | [ Str text ] ->
        let m = mangle_component text in
        if is_ambiguous m 0 then "00" ^ m else m
    | Str text :: (previous :: _ as rest) ->
        let m = mangle_component text in
        let after_underscore =
          match previous with
          | Str previous -> String.ends_with ~suffix:"_" previous
          | Num _ -> false
        in
        mangle_reversed rest
        ^ (if after_underscore || is_ambiguous m 0 then "_00" else "_")
        ^ m
    | [ Num number ] -> number ^ "_"
    | Num number :: rest -> mangle_reversed rest ^ "_" ^ number ^ "_"
  in
  mangle_reversed (List.rev name)

(* OxCaml identifiers *)

(* Converts camel case to snake case and replaces the characters that cannot
   appear in an OxCaml identifier. *)
let snake text =
  let buf = Buffer.create (String.length text + 8) in
  let after_lower = ref false in
  List.iter
    (fun c ->
      (match ascii c with
      | Some ('A' .. 'Z' as c) ->
          if !after_lower then Buffer.add_char buf '_';
          Buffer.add_char buf (Char.lowercase_ascii c)
      | Some (('a' .. 'z' | '0' .. '9' | '_' | '\'') as c) ->
          Buffer.add_char buf c
      | Some '?' -> Buffer.add_string buf "_opt"
      | Some '!' -> Buffer.add_string buf "_exn"
      | Some '.' -> Buffer.add_char buf '_'
      | Some _ | None -> Printf.bprintf buf "_u%x" (Uchar.to_int c));
      after_lower :=
        match ascii c with
        | Some ('a' .. 'z' | '0' .. '9') -> true
        | Some _ | None -> false)
    (code_points text);
  Buffer.contents buf

let starts_with_lower text =
  String.length text > 0
  && match text.[0] with 'a' .. 'z' -> true | _ -> false

(* [ident], followed by the underscores that make it an identifier that is not
   [reserved]. One underscore is not always enough: [addr] is a predefined
   type, and [addr_] is a keyword. *)
let rec unreserved ~reserved ident =
  if reserved ident then unreserved ~reserved (ident ^ "_") else ident

(* A lowercase OxCaml identifier for a Lean name, which is not [reserved]. *)
let lower_ident ~reserved name =
  let ident =
    String.concat "_"
      (List.map
         (fun component -> snake (component_text component))
         (erase_macro_scopes name))
  in
  let ident =
    if
      String.equal ident "_"
      || not (starts_with_lower ident || String.starts_with ~prefix:"_" ident)
    then "x" ^ ident
    else ident
  in
  unreserved ~reserved ident

(* An uppercase OxCaml identifier for a Lean name. *)
let upper_ident name =
  let ident = lower_ident ~reserved:(fun _ -> false) name in
  if starts_with_lower ident then String.capitalize_ascii ident else "C" ^ ident

(* [ident], or [ident] with the first numeric suffix that makes [used]
   false. *)
let fresh ~used ident =
  if not (used ident) then ident
  else
    let rec with_suffix i =
      let candidate = Printf.sprintf "%s_%d" ident i in
      if used candidate then with_suffix (i + 1) else candidate
    in
    with_suffix 2

(* A different identifier for each item. An item has the identifier [wanted]
   if no other item wants it, or if it [keeps] it. Otherwise it has the
   identifier [other], which must differ from those of all the other items.

   The identifier of an item therefore depends on the item, and on whether
   other items want the same identifier, but not on the order of the items. A
   new declaration then cannot silently take the identifier of an existing
   one, unless it [keeps] it. *)
let distinct items ~wanted ~other ~keeps =
  let count = Hashtbl.create 16 in
  let wanted_idents = List.map wanted items in
  List.iter
    (fun ident ->
      Hashtbl.replace count ident
        (1 + Option.value (Hashtbl.find_opt count ident) ~default:0))
    wanted_idents;
  List.map2
    (fun item ident ->
      if Int.equal (Hashtbl.find count ident) 1 || keeps item then ident
      else other item)
    items wanted_idents

(* [distinct] for Lean names. Of the names for which [ident] returns the same
   identifier, the name that is spelt as that identifier keeps it. The others
   have the identifier followed by [_Lean_] and their own Lean name (see
   [mangle]). [ident] returns identifiers that have no capital letter after
   their first character, so an identifier with [_Lean_] differs from all of
   them. *)
let distinct_idents ident names =
  distinct names ~wanted:ident
    ~other:(fun name -> ident name ^ "_Lean_" ^ mangle name)
    ~keeps:(fun name -> String.equal (display name) (ident name))

(* The Latin letters that stand for the Greek letters alpha, beta, gamma,
   delta, epsilon, sigma, tau, iota, kappa, mu, rho, phi, psi and omega in the
   name of a type variable. *)
let greek =
  [
    (0x3b1, 'a');
    (0x3b2, 'b');
    (0x3b3, 'c');
    (0x3b4, 'd');
    (0x3b5, 'e');
    (0x3c3, 's');
    (0x3c4, 't');
    (0x3b9, 'i');
    (0x3ba, 'k');
    (0x3bc, 'm');
    (0x3c1, 'r');
    (0x3c6, 'f');
    (0x3c8, 'p');
    (0x3c9, 'w');
  ]

(* The keywords are those of the default edition (see [-keywords]), which
   [Lexer.init] installs. A generated interface is compiled with them. *)
let is_keyword = Lexer.is_keyword

(* The name of the type variable for a binder of the given Lean name, which
   differs from the names that are [used]. *)
let type_variable ~used name =
  let latin = Buffer.create 16 in
  List.iter
    (fun c ->
      match List.assoc_opt (Uchar.to_int c) greek with
      | Some letter -> Buffer.add_char latin letter
      | None -> Buffer.add_utf_8_uchar latin c)
    (code_points (display (erase_macro_scopes name)));
  let ident =
    String.concat ""
      (List.filter_map
         (fun c ->
           match c with
           | 'A' .. 'Z' | 'a' .. 'z' | '0' .. '9' | '_' ->
               Some (String.make 1 c)
           | _ -> None)
         (List.of_seq (String.to_seq (snake (Buffer.contents latin)))))
  in
  let ident = if starts_with_lower ident then ident else "t" ^ ident in
  fresh ~used (unreserved ~reserved:is_keyword ident)

(* The type variables for the binders of the given Lean names, in order. *)
let type_variables binders =
  List.rev
    (List.fold_left
       (fun variables binder ->
         let used ident = List.exists (String.equal ident) variables in
         type_variable ~used binder :: variables)
       [] binders)

(* Types *)

(* The OxCaml type of each built-in type. *)
let builtin_type : Lcnf_interface.builtin -> string = function
  | Object -> "Lean_value.t"
  | Unchecked -> "Lean_value.unchecked"
  | Unchecked_pure -> "Lean_value.unchecked_pure"
  | Action n -> Printf.sprintf "Lean_value.action%d" n
  | Unit -> "unit"
  | Token -> "Lean_value.token"
  | Erased -> "Lean_value.erased"
  | Real_world -> "Lean_types.Real_world.t"
  | Nat -> "Lean_types.Nat.t"
  | Int -> "Lean_types.Int.t"
  | Char -> "Lean_types.Char.t"
  | String -> "string"
  | Bool -> "bool"
  | Float -> "float"
  | Float32 -> "float32"
  | Uint8 -> "Lean_types.Uint8.t"
  | Uint16 -> "Lean_types.Uint16.t"
  | Uint32 -> "Lean_types.Uint32.t"
  | Uint64 -> "int64"
  | Usize -> "nativeint"
  | Int8 -> "Lean_types.Int8.t"
  | Int16 -> "Lean_types.Int16.t"
  | Int32 -> "Lean_types.Int32.t"
  | Byte_array -> "Lean_types.Byte_array.t"
  | Float_array -> "Lean_types.Float_array.t"
  | Unboxed_float -> "float#"
  | Unboxed_float32 -> "float32_u"
  | Unboxed_uint64 -> "int64_u"
  | Unboxed_usize -> "nativeint_u"
  | Unboxed_small -> "int#"
  | Array -> "Lean_types.Array.t"
  | Thunk -> "Lean_types.Thunk.t"
  | Task -> "Lean_types.Task.t"
  | List -> "list"
  | Option -> "option"
  | Result -> "result"

(* The names of the types of the initial environment, whichever language
   extensions are enabled. *)
let predefined_types () =
  let add_type id (_ : Types.type_declaration) names = Ident.name id :: names in
  Predef.build_initial_env add_type
    (fun _ (_ : Types.extension_constructor) names -> names)
    (fun _ (_ : Types.jkind_declaration) names -> names)
    []
  |> Predef.add_simd_stable_extension_types add_type
  |> Predef.add_simd_beta_extension_types add_type
  |> Predef.add_simd_alpha_extension_types add_type
  |> Predef.add_small_number_extension_types add_type
  |> Predef.add_small_number_beta_extension_types add_type
  |> Predef.add_or_null add_type
  |> Predef.add_runtime_metaprogramming_types add_type

(* Names of OxCaml types that the generated types must not shadow. These are
   the types of the initial environment, and the built-in types that an
   interface names without a module. A type of the same name declared earlier
   in the interface would replace such a type. The unboxed types [float#] and
   [int#] are named after [float] and [int], which are among these names. *)
let reserved_types =
  lazy
    (let is_ident name =
       String.for_all
         (function 'a' .. 'z' | '0' .. '9' | '_' -> true | _ -> false)
         name
     in
     let table = Hashtbl.create 64 in
     List.iter
       (fun name -> Hashtbl.replace table name ())
       (predefined_types ()
       @ List.filter is_ident (List.map builtin_type Lcnf_interface.builtins));
     table)

let is_reserved_type name =
  is_keyword name || Hashtbl.mem (Lazy.force reserved_types) name

(* The identifiers of the types of a unit, by their Lean names. *)
let type_idents (types : Lcnf_interface.type_decl list) =
  let names = List.map Lcnf_interface.type_name types in
  let idents = Hashtbl.create 16 in
  List.iter2 (Hashtbl.replace idents) names
    (distinct_idents (lower_ident ~reserved:is_reserved_type) names);
  idents

let paren condition text = if condition then "(" ^ text ^ ")" else text

(* The text of a type. [prec] is 0 where an arrow may appear, 1 where a tuple
   may appear, and 2 otherwise. [variables] contains the type variables in
   scope, and [path] returns the OxCaml path of a declared type. *)
let rec print_type ~path ~variables prec (ty : Lcnf_interface.ty) =
  let print = print_type ~path ~variables in
  let apply constr = function
    | [] -> constr
    | [ arg ] -> print 2 arg ^ " " ^ constr
    | args -> "(" ^ String.concat ", " (List.map (print 0) args) ^ ") " ^ constr
  in
  match ty with
  | Var index -> "'" ^ List.nth variables index
  | Builtin (builtin, args) -> apply (builtin_type builtin) args
  | Declared { module_name; type_name; args } ->
      apply (path ~module_name ~type_name) args
  | Arrow (param, result) ->
      paren (prec > 0) (print 1 param ^ " -> " ^ print 0 result)
  | Tuple items ->
      paren (prec > 1) (String.concat " * " (List.map (print 2) items))

(* The parameter types and the result type of a function type. *)
let rec spine : Lcnf_interface.ty -> Lcnf_interface.ty list = function
  | Arrow (param, result) -> param :: spine result
  | (Var _ | Builtin _ | Declared _ | Tuple _) as ty -> [ ty ]

(* Declarations *)

(* The name of a constructor of a variant, before the names of the
   constructors of the variant are made distinct. A constructor is named after
   the last component of its Lean name. Constructors of different types can
   have the same name, as the fields of different records can: OxCaml tells
   them apart by their types. *)
let constructor_ident name =
  (* The name of a constructor generated by a macro ends with a number. *)
  let last =
    match List.rev (erase_macro_scopes name) with
    | last :: _ -> component_text last
    | [] -> ""
  in
  upper_ident [ Str last ]

(* CR-someday mshinwell: the interface is printed as text here. Consider building
   a [Parsetree.signature] with [Ast_helper] and printing it with [Pprintast]. *)

(* The declaration of a type, after [type] or [and]. *)
let type_declaration ~path ~ident decl =
  let variables = type_variables (Lcnf_interface.params decl) in
  let print = print_type ~path ~variables in
  let params =
    match variables with
    | [] -> ""
    | [ variable ] -> "'" ^ variable ^ " "
    | _ :: _ :: _ ->
        "("
        ^ String.concat ", "
            (List.map (fun variable -> "'" ^ variable) variables)
        ^ ") "
  in
  let lhs = params ^ ident in
  let equals : Lcnf_interface.visibility -> string = function
    | Public -> lhs ^ " ="
    | Private -> lhs ^ " = private"
  in
  let attribute : Lcnf_interface.representation -> string = function
    | Boxed -> ""
    | Unboxed -> " [@@unboxed]"
  in
  match Lcnf_interface.kind decl with
  | Abstract -> lhs
  | Variant (visibility, representation, []) ->
      equals visibility ^ " |" ^ attribute representation
  | Variant (visibility, representation, constructors) ->
      let idents =
        distinct
          (List.map fst constructors)
          ~wanted:constructor_ident
          ~other:(fun name -> constructor_ident name ^ "_Lean_" ^ mangle name)
          ~keeps:(fun _ -> false)
      in
      equals visibility
      ^ String.concat ""
          (List.map2
             (fun ident (_, fields) ->
               "\n  | " ^ ident
               ^
               match fields with
               | [] -> ""
               | _ :: _ ->
                   " of " ^ String.concat " * " (List.map (print 2) fields))
             idents constructors)
      ^ attribute representation
  | Record (visibility, representation, fields) ->
      let idents =
        distinct_idents (lower_ident ~reserved:is_keyword) (List.map fst fields)
      in
      equals visibility ^ " {"
      ^ String.concat ""
          (List.map2
             (fun ident (_, ty) -> "\n  " ^ ident ^ " : " ^ print 0 ty ^ ";")
             idents fields)
      ^ "\n}" ^ attribute representation

(* The width beyond which the declaration of a value in an interface is
   split over several lines. *)
let max_line_length = 80

let value_declaration ~path ~ident value =
  let ty = Lcnf_interface.value_type value in
  let variables = type_variables (Lcnf_interface.binders value) in
  let print = print_type ~path ~variables in
  let line = "val " ^ ident ^ " : " ^ print 0 ty in
  if String.length line <= max_line_length then line
  else
    "val " ^ ident ^ " :\n  "
    ^ String.concat " ->\n  " (List.map (print 1) (spine ty))

(* A name for use in a comment of the interface. OxCaml lexes string literals
   in comments, both quoted ([{id|...|id}]) and ordinary ones, and ends a
   comment at the characters that close it. The characters that could start a
   string literal or end a comment are therefore replaced. *)
let comment_text text =
  String.map (function '"' | '*' | '{' -> '?' | c -> c) text

let header module_name =
  "(* The Lean module " ^ comment_text module_name
  ^ ": interface generated by ocamlopt. Do not edit. *)"

(* The unit of the module with the given Lean name. *)
let unit_of_module name =
  Lean_paths.unit_of_components (List.map component_text name)

let render ~find ~unit file =
  Lexer.init ();
  let description = Lcnf_interface.read file in
  let described = Lcnf_interface.module_name description in
  let module_name = display described in
  (* The description of another module would give the interface of that
     module to this unit. *)
  if not (String.equal (unit_of_module described) unit) then
    raise (Error (Other_unit { file; module_name; unit }));
  let types = Lcnf_interface.types description in
  let values = Lcnf_interface.values description in
  let own = type_idents types in
  (* The identifiers of the types of the other units, by the names of their
     modules. *)
  let foreign = Hashtbl.create 8 in
  let path ~module_name:type_module ~type_name =
    let ident ~unit idents =
      match Hashtbl.find_opt idents type_name with
      | Some ident -> ident
      | None ->
          raise
            (Error
               (Type_not_described
                  { module_name; unit; type_name = display type_name }))
    in
    let unit = unit_of_module type_module in
    if equal_name type_module described then ident ~unit own
    else
      let idents =
        match Hashtbl.find_opt foreign type_module with
        | Some idents -> idents
        | None ->
            let idents =
              match find unit with
              | Some file ->
                  (* The whole description is read, so that a file that the
                     exporter did not write is an error and not a guess. The
                     types of another module would be taken for those of
                     this one, where they have the same Lean names. *)
                  let other = Lcnf_interface.read file in
                  let found = Lcnf_interface.module_name other in
                  if not (equal_name found type_module) then
                    raise
                      (Error
                         (Other_module
                            {
                              file;
                              found = display found;
                              expected = display type_module;
                            }));
                  type_idents (Lcnf_interface.types other)
              | None ->
                  raise
                    (Error
                       (Description_not_found
                          { module_name; unit; type_name = display type_name }))
            in
            Hashtbl.replace foreign type_module idents;
            idents
      in
      unit ^ "." ^ ident ~unit idents
  in
  let buf = Buffer.create 4096 in
  Buffer.add_string buf (header module_name);
  Buffer.add_char buf '\n';
  let type_ident decl = Hashtbl.find own (Lcnf_interface.type_name decl) in
  (* The types form one recursive group. *)
  List.iteri
    (fun i decl ->
      Printf.bprintf buf "\n%s %s\n"
        (if i = 0 then "type" else "and")
        (type_declaration ~path ~ident:(type_ident decl) decl))
    types;
  (* The declaration [main] is always named [main], even if another
     declaration, such as [Main], would otherwise have had that name. A
     program runs [main] under that name, and OxCaml code can also call it
     under that name. *)
  let idents =
    distinct_idents
      (lower_ident ~reserved:is_keyword)
      (List.map Lcnf_interface.value_name values)
  in
  List.iter2
    (fun ident value ->
      Printf.bprintf buf "\n(* %s *)\n%s\n"
        (comment_text (display (Lcnf_interface.value_name value)))
        (value_declaration ~path ~ident value))
    idents values;
  Buffer.contents buf

let report_error_doc ppf = function
  | Description_not_found { module_name; unit; type_name } ->
      Format_doc.fprintf ppf
        "The interface of the Lean module %s names the type %s of the unit %s, \
         but %s.lean-deps, which describes the types of that unit, was not \
         found: compile the module of that unit first."
        module_name type_name unit unit
  | Type_not_described { module_name; unit; type_name } ->
      Format_doc.fprintf ppf
        "The interface of the Lean module %s names the type %s of the unit %s, \
         but %s.lean-deps does not describe that type: compile the module of \
         that unit again."
        module_name type_name unit unit
  | Other_unit { file; module_name; unit } ->
      Format_doc.fprintf ppf
        "%s describes the interface of the Lean module %s, and not that of the \
         unit %s, whose description it should be: compile the module of the \
         unit %s again."
        file module_name unit unit
  | Other_module { file; found; expected } ->
      Format_doc.fprintf ppf
        "%s describes the interface of the Lean module %s, and not that of the \
         Lean module %s, one of whose types the interface being written names. \
         The two modules have the same unit, and the file is that of the unit: \
         compile the module %s into the directory of the file, and keep only \
         one of the two modules there."
        file found expected expected

let () =
  Location.register_error_of_exn (function
    | Error err -> Some (Location.error_of_printer report_error_doc err)
    | _ -> None)

let report_error = Format_doc.compat report_error_doc
