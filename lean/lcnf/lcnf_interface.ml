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

type component =
  | Str of string
  | Num of string

type name = component list

type builtin =
  | Object
  | Unchecked
  | Unchecked_pure
  | Unit
  | Real_world
  | Nat
  | Int
  | Char
  | String
  | Bool
  | Float
  | Float32
  | Uint8
  | Uint16
  | Uint32
  | Uint64
  | Usize
  | Int8
  | Int16
  | Int32
  | Byte_array
  | Float_array
  | Unboxed_float
  | Unboxed_float32
  | Unboxed_uint64
  | Unboxed_usize
  | Unboxed_small
  | Array
  | Thunk
  | Task
  | List
  | Option
  | Result

(* The tag and the number of parameters of each built-in type. *)
let builtin_tags =
  [ "object", Object, 0;
    "unchecked", Unchecked, 0;
    "unchecked-pure", Unchecked_pure, 1;
    "unit", Unit, 0;
    "real-world", Real_world, 0;
    "nat", Nat, 0;
    "int", Int, 0;
    "char", Char, 0;
    "string", String, 0;
    "bool", Bool, 0;
    "float", Float, 0;
    "float32", Float32, 0;
    "uint8", Uint8, 0;
    "uint16", Uint16, 0;
    "uint32", Uint32, 0;
    "uint64", Uint64, 0;
    "usize", Usize, 0;
    "int8", Int8, 0;
    "int16", Int16, 0;
    "int32", Int32, 0;
    "byte-array", Byte_array, 0;
    "float-array", Float_array, 0;
    "unboxed-float", Unboxed_float, 0;
    "unboxed-float32", Unboxed_float32, 0;
    "unboxed-uint64", Unboxed_uint64, 0;
    "unboxed-usize", Unboxed_usize, 0;
    "unboxed-small", Unboxed_small, 0;
    "array", Array, 1;
    "thunk", Thunk, 1;
    "task", Task, 1;
    "list", List, 1;
    "option", Option, 1;
    "result", Result, 2 ]

let builtins = List.map (fun (_, builtin, _) -> builtin) builtin_tags

type ty =
  | Var of int
  | Builtin of builtin * ty list
  | Declared of
      { module_name : name;
        type_name : name;
        args : ty list
      }
  | Tuple of ty list
  | Arrow of ty * ty

type visibility =
  | Public
  | Private

type representation =
  | Boxed
  | Unboxed

type kind =
  | Abstract
  | Variant of visibility * representation * (name * ty list) list
  | Record of visibility * representation * (name * ty) list

type type_decl =
  { type_name : name;
    params : name list;
    kind : kind
  }

type value =
  { value_name : name;
    binders : name list;
    ty : ty
  }

type t =
  { module_name : name;
    types : type_decl list;
    values : value list
  }

type error =
  | Cannot_read of string
  | No_description
  | Second_description
  | Not_an_sexp
  | Expected of
      { expected : string;
        found : string
      }
  | Unbound_variable of
      { index : int;
        bound : int
      }

exception Error of Location.t * error

type sexp = Lcnf_sexp.t

(* An error in the line being read, in the text between the two offsets. *)
exception Error_at of int * int * error

let fail_at (sexp : sexp) error =
  raise (Error_at (sexp.start, sexp.stop, error))

let expected sexp what =
  fail_at sexp
    (Expected
       { expected = what;
         found = Format.asprintf "%a" Lcnf_sexp.print_outline sexp
       })

let is_decimal s =
  (not (String.equal s ""))
  && String.for_all (function '0' .. '9' -> true | _ -> false) s

(* The inverse of [nameText] in LcnfExport/Sexp.lean. In a string component, a
   dot or a backslash is preceded by a backslash, and [\#] is prepended if the
   component consists only of digits. The anonymous name is [\@]. *)
let name (sexp : sexp) : name =
  let text =
    match sexp.form with
    | String text -> text
    | Atom _ | List _ -> expected sexp "a quoted Lean name"
  in
  let len = String.length text in
  let buf = Buffer.create len in
  let component ~quoted =
    let s = Buffer.contents buf in
    Buffer.clear buf;
    if (not quoted) && is_decimal s then Num s else Str s
  in
  (* [quoted] is whether the component being read started with [\#]. *)
  let rec go i ~quoted components =
    if i >= len
    then List.rev (component ~quoted :: components)
    else
      match text.[i] with
      | '.' -> go (i + 1) ~quoted:false (component ~quoted :: components)
      | '\\' when i + 1 >= len -> expected sexp "a Lean name"
      | '\\' when Char.equal text.[i + 1] '#' && Buffer.length buf = 0 ->
        go (i + 2) ~quoted:true components
      | '\\' ->
        Buffer.add_char buf text.[i + 1];
        go (i + 2) ~quoted components
      | c ->
        Buffer.add_char buf c;
        go (i + 1) ~quoted components
  in
  if String.equal text "\\@" then [] else go 0 ~quoted:false []

let names (sexp : sexp) =
  match sexp.form with
  | List items -> List.map name items
  | Atom _ | String _ -> expected sexp "a list of Lean names"

let index (sexp : sexp) =
  match sexp.form with
  | Atom s when is_decimal s -> (
    match int_of_string_opt s with
    | Some n -> n
    | None -> expected sexp "the index of a type variable")
  | Atom _ | String _ | List _ -> expected sexp "the index of a type variable"

(* [bound] is the number of type variables in scope. *)
let rec ty ~bound (sexp : sexp) =
  let builtin tag args =
    match
      List.find_opt (fun (name, _, _) -> String.equal name tag) builtin_tags
    with
    | Some (_, builtin, arity) when List.compare_length_with args arity = 0 ->
      Builtin (builtin, List.map (ty ~bound) args)
    | Some _ | None -> expected sexp "a type"
  in
  match sexp.form with
  | Atom tag -> builtin tag []
  | List [{ form = Atom "var"; _ }; variable] ->
    let index = index variable in
    if index >= bound
    then fail_at variable (Unbound_variable { index; bound })
    else Var index
  | List ({ form = Atom "declared"; _ } :: module_name :: type_name :: args) ->
    Declared
      { module_name = name module_name;
        type_name = name type_name;
        args = List.map (ty ~bound) args
      }
  | List ({ form = Atom "tuple"; _ } :: (_ :: _ :: _ as items)) ->
    Tuple (List.map (ty ~bound) items)
  | List ({ form = Atom "arrow"; _ } :: (_ :: _ :: _ as items)) ->
    let rec arrow = function
      | [] -> expected sexp "a type"
      | [result] -> ty ~bound result
      | param :: rest ->
        let param = ty ~bound param in
        Arrow (param, arrow rest)
    in
    arrow items
  | List ({ form = Atom tag; _ } :: (_ :: _ as args)) -> builtin tag args
  | String _ | List _ -> expected sexp "a type"

let visibility (sexp : sexp) =
  match sexp.form with
  | Atom "public" -> Public
  | Atom "private" -> Private
  | Atom _ | String _ | List _ -> expected sexp "public or private"

(* The mark [unboxed] at the head of a list, if it is there, and the rest of the
   list. *)
let representation (items : sexp list) =
  match items with
  | { form = Atom "unboxed"; _ } :: items -> Unboxed, items
  | items -> Boxed, items

let kind ~bound (sexp : sexp) =
  match sexp.form with
  | Atom "abstract" -> Abstract
  | List ({ form = Atom "variant"; _ } :: visible :: rest) ->
    let ctor (sexp : sexp) =
      match sexp.form with
      | List (ctor :: fields) -> name ctor, List.map (ty ~bound) fields
      | Atom _ | String _ | List [] ->
        expected sexp "a constructor and the types of its fields"
    in
    let representation, ctors = representation rest in
    Variant (visibility visible, representation, List.map ctor ctors)
  | List ({ form = Atom "record"; _ } :: visible :: rest) ->
    let field (sexp : sexp) =
      match sexp.form with
      | List [field; field_ty] -> name field, ty ~bound field_ty
      | Atom _ | String _ | List _ -> expected sexp "a field and its type"
    in
    let representation, fields = representation rest in
    Record (visibility visible, representation, List.map field fields)
  | Atom _ | String _ | List _ ->
    expected sexp "abstract, (variant ...) or (record ...)"

let type_decl (sexp : sexp) =
  match sexp.form with
  | List [{ form = Atom "type"; _ }; type_name; params; described] ->
    let params = names params in
    { type_name = name type_name;
      params;
      kind = kind ~bound:(List.length params) described
    }
  | Atom _ | String _ | List _ -> expected sexp "(type ...)"

let value (sexp : sexp) =
  match sexp.form with
  | List [{ form = Atom "value"; _ }; value_name; binders; described] ->
    let binders = names binders in
    { value_name = name value_name;
      binders;
      ty = ty ~bound:(List.length binders) described
    }
  | Atom _ | String _ | List _ -> expected sexp "(type ...) or (value ...)"

let is_type (sexp : sexp) =
  match sexp.form with
  | List ({ form = Atom "type"; _ } :: _) -> true
  | Atom _ | String _ | List _ -> false

(* The source location of the text of [contents] between two offsets. *)
let location_in ~file contents ~start ~stop =
  let position offset =
    let lnum = ref 1 and bol = ref 0 in
    for i = 0 to min offset (String.length contents) - 1 do
      if Char.equal contents.[i] '\n'
      then (
        incr lnum;
        bol := i + 1)
    done;
    { Lexing.pos_fname = file;
      pos_lnum = !lnum;
      pos_bol = !bol;
      pos_cnum = offset
    }
  in
  { Location.loc_start = position start;
    loc_end = position stop;
    loc_ghost = false
  }

(* Applies [read] to the module and the items of the description in [file]. The
   dependencies of the unit come first, one to a line. The sections of the file
   follow, from the first line that begins with a parenthesis. Each is a list
   that starts with the name of the section, and the description is the section
   [interface]. *)
let with_description file read =
  let contents =
    try In_channel.with_open_bin file In_channel.input_all
    with Sys_error message ->
      raise (Error (Location.in_file file, Cannot_read message))
  in
  let len = String.length contents in
  let rec first_section offset =
    if offset >= len || Char.equal contents.[offset] '('
    then offset
    else
      match String.index_from_opt contents offset '\n' with
      | Some newline -> first_section (newline + 1)
      | None -> len
  in
  let offset = first_section 0 in
  let fail start stop error =
    let start = offset + start and stop = offset + stop in
    raise (Error (location_in ~file contents ~start ~stop, error))
  in
  let description (sexp : sexp) =
    match sexp.form with
    | List ({ form = Atom "interface"; _ } :: module_name :: items) ->
      Some (sexp, module_name, items)
    | Atom _ | String _ | List _ -> None
  in
  match
    List.filter_map description
      (Lcnf_sexp.parse (String.sub contents offset (len - offset)))
  with
  | [(_, module_name, items)] -> (
    try read (name module_name) items
    with Error_at (start, stop, error) -> fail start stop error)
  | [] -> raise (Error (Location.in_file file, No_description))
  | _ :: ((second : sexp), _, _) :: _ ->
    fail second.start second.stop Second_description
  | exception Lcnf_sexp.Error (start, stop, _) -> fail start stop Not_an_sexp

let read file =
  with_description file (fun module_name items ->
      let types, values = List.partition is_type items in
      { module_name;
        types = List.map type_decl types;
        values = List.map value values
      })

let read_types file =
  with_description file (fun module_name items ->
      module_name, List.map type_decl (List.filter is_type items))

(* The accessors come after the functions that read a declaration, some of which
   have their names. *)

let type_name (decl : type_decl) = decl.type_name

let params (decl : type_decl) = decl.params

let kind (decl : type_decl) = decl.kind

let value_name value = value.value_name

let binders value = value.binders

let value_type value = value.ty

let module_name description = description.module_name

let types description = description.types

let values description = description.values

let report_error ppf error =
  let open Format_doc in
  match error with
  | Cannot_read message -> fprintf ppf "%s" message
  | No_description ->
    fprintf ppf
      "This file does not describe the interface of its unit; expected \
       (interface ...) after the dependencies, as written by the exporter of \
       this compiler"
  | Second_description ->
    fprintf ppf
      "This file describes the interface of its unit a second time; expected \
       one (interface ...), as written by the exporter of this compiler"
  | Not_an_sexp ->
    fprintf ppf
      "The text after the dependencies is not a sequence of s-expressions"
  | Expected { expected; found } ->
    fprintf ppf "Expected %s, got %s" expected found
  | Unbound_variable { index; bound } ->
    fprintf ppf "Type variable %d is not bound; %d are in scope" index bound

let () =
  Location.register_error_of_exn (function
    | Error (loc, error) ->
      Some (Location.error_of_printer ~loc report_error error)
    | _ -> None)
