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

type ty =
  | Object
  | Tobject
  | Tagged
  | Erased
  | Void
  | Uint8
  | Uint16
  | Uint32
  | Uint64
  | Usize
  | Float
  | Float32

type var = int

type arg =
  | Var of var
  | Erased_arg

type binder =
  { var : var;
    hint : string;
    ty : ty
  }

type ctor =
  { ctor_name : string;
    cidx : int;
    size : int;
    usize : int;
    ssize : int;
    scalars : (int * ty) list
  }

type inductive =
  { type_name : string;
    ctors : ctor list
  }

type lit =
  | Nat of string
  | Str of string
  | Bytes of string
  | U8 of int
  | U16 of int
  | U32 of int
  | U64 of int64
  | Usize_lit of int64
  | F64 of int64
  | F32 of int32

type value =
  | Lit of lit
  | Erased_value
  | Ap of var * arg list
  | Mk of string * arg list
  | Plain_object of int * arg list
  | Oproj of int * var
  | Uproj of int * var
  | Sproj of int * var
  | Fap of string * arg list
  | Pap of string * arg list
  | Box of ty * var
  | Unbox of var
  | Ctor_index of string * var

type code =
  | Let of binder * value * code
  | Jp of var * binder list * code * code
  | Jmp of var * arg list
  | Cases of var * string option * alt list
  | Ret of var
  | Unreach
  | Uset of var * int * var * code
  | Sset of var * int * var * code

and alt =
  | Alt of string * code
  | Default of code

type body =
  | Code of code
  | Once of code
  | Extern of string
  | Init of string
  | Import of string
  | Extern_unsupported of string

type location =
  { file : string;
    line : int;
    column : int;
    end_line : int;
    end_column : int
  }

type inline_attribute =
  | Default_inline
  | Inline
  | Noinline
  | Macro_inline
  | Inline_if_reduce
  | Always_inline

type decl =
  { name : string;
    is_root : bool;
    params : binder list;
    result : ty;
    loc : location option;
    inline : inline_attribute;
    body : body
  }

type t =
  { file : string;
    module_name : string;
    decls : decl list;
    inductives : inductive list;
    init_order : string list;
    missing : string list
  }

let display_name name =
  let len = String.length name in
  let buf = Buffer.create len in
  let rec go i =
    if i < len
    then
      match name.[i] with
      | '\\' when i + 1 < len ->
        (match name.[i + 1] with
        | '#' -> ()
        | '@' -> Buffer.add_string buf "[anonymous]"
        | c -> Buffer.add_char buf c);
        go (i + 2)
      | c ->
        Buffer.add_char buf c;
        go (i + 1)
  in
  go 0;
  Buffer.contents buf

let synthetic_param ~hint ty = { var = -1; hint; ty }

let ty_is_scalar = function
  | Object | Tobject | Tagged | Erased | Void -> false
  | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float | Float32 -> true

exception Error of string

let error fmt = Format.kasprintf (fun msg -> raise (Error msg)) fmt

let in_declaration name f =
  match f () with
  | result -> result
  | exception Error msg -> error "In declaration %s: %s" (display_name name) msg

let report_errors ~file f =
  match f () with
  | result -> result
  | exception Error msg ->
    Location.raise_errorf ~loc:(Location.in_file file) "%s" msg

(* S-expressions *)

(** An s-expression, with the offsets of its first character and of the
    character after it. *)
type sexp =
  { start : int;
    stop : int;
    form : form
  }

and form =
  | Atom of string
  | String of string
  | List of sexp list

(** An error in the file being read, in the text between the two offsets. *)
exception Error_at of int * int * string

let fail_between start stop fmt =
  Format.kasprintf (fun msg -> raise (Error_at (start, stop, msg))) fmt

let fail_at sexp fmt = fail_between sexp.start sexp.stop fmt

let hex_value c =
  match c with
  | '0' .. '9' -> Some (Char.code c - Char.code '0')
  | 'a' .. 'f' -> Some (Char.code c - Char.code 'a' + 10)
  | 'A' .. 'F' -> Some (Char.code c - Char.code 'A' + 10)
  | _ -> None

(** The top-level s-expressions of [s]. The stack used does not grow with the
    nesting depth of the input. *)
let parse_sexps (s : string) : sexp list =
  let len = String.length s in
  let rec skip i =
    if i < len
    then match s.[i] with ' ' | '\n' | '\t' | '\r' -> skip (i + 1) | _ -> i
    else i
  in
  (* In a string, a quote or a backslash is preceded by a backslash, and [\xHH]
     denotes the byte with hexadecimal code [HH]. *)
  let string_lit start =
    let buf = Buffer.create 16 in
    let rec go i =
      if i >= len
      then
        fail_between start len
          "Unterminated string; expected a closing quote before the end of the \
           file"
      else
        match s.[i] with
        | '"' -> { start; stop = i + 1; form = String (Buffer.contents buf) }
        | '\\' -> (
          match if i + 1 < len then Some s.[i + 1] else None with
          | Some (('"' | '\\') as c) ->
            Buffer.add_char buf c;
            go (i + 2)
          | Some 'x' -> (
            let digit j = if j < len then hex_value s.[j] else None in
            match digit (i + 2), digit (i + 3) with
            | Some high, Some low ->
              Buffer.add_char buf (Char.chr ((high * 16) + low));
              go (i + 4)
            | (Some _ | None), _ ->
              fail_between i
                (min len (i + 4))
                "Expected two hexadecimal digits after \\x")
          | Some _ | None ->
            fail_between i
              (min len (i + 2))
              "Unknown escape in a string; expected \\\", \\\\ or \\x followed \
               by two hexadecimal digits")
        | c ->
          Buffer.add_char buf c;
          go (i + 1)
    in
    go (start + 1)
  in
  let atom start =
    let rec go j =
      if j < len
      then
        match s.[j] with
        | ' ' | '\n' | '\t' | '\r' | '(' | ')' | '"' -> j
        | _ -> go (j + 1)
      else j
    in
    let stop = go start in
    { start; stop; form = Atom (String.sub s start (stop - start)) }
  in
  (* [items] contains the elements of the innermost open list read so far, in
     reverse order. [enclosing] contains those of the enclosing lists, with the
     offsets of their opening parentheses. *)
  let rec go i ~enclosing ~items =
    let i = skip i in
    if i >= len
    then
      match enclosing with
      | [] -> List.rev items
      | (opening, _) :: _ ->
        fail_between opening (opening + 1)
          "Expected ')' for this list; reached the end of the file"
    else
      match s.[i], enclosing with
      | '(', _ -> go (i + 1) ~enclosing:((i, items) :: enclosing) ~items:[]
      | ')', [] -> fail_between i (i + 1) "Unmatched ')'"
      | ')', (opening, outer) :: enclosing ->
        let list =
          { start = opening; stop = i + 1; form = List (List.rev items) }
        in
        go (i + 1) ~enclosing ~items:(list :: outer)
      | '"', _ ->
        let item = string_lit i in
        go item.stop ~enclosing ~items:(item :: items)
      | _, _ ->
        let item = atom i in
        go item.stop ~enclosing ~items:(item :: items)
  in
  go 0 ~enclosing:[] ~items:[]

(** Prints the outline of an s-expression. *)
let rec print_sexp_to_depth depth ppf sexp =
  match sexp.form with
  | Atom s -> Format.pp_print_string ppf s
  | String s -> Format.fprintf ppf "%S" s
  | List [] -> Format.pp_print_string ppf "()"
  | List (_ :: _) when depth <= 0 -> Format.pp_print_string ppf "(...)"
  | List (_ :: _ as l) ->
    let shown = List.filteri (fun i _ -> i < 8) l in
    Format.fprintf ppf "(%a%s)"
      (Format.pp_print_list
         ~pp_sep:(fun ppf () -> Format.pp_print_char ppf ' ')
         (print_sexp_to_depth (depth - 1)))
      shown
      (if List.compare_length_with l 8 > 0 then " ..." else "")

let print_sexp = print_sexp_to_depth 2

let expected sexp what = fail_at sexp "Expected %s, got %a" what print_sexp sexp

(* Atoms and strings *)

let is_decimal s =
  (not (String.equal s ""))
  && String.for_all (function '0' .. '9' -> true | _ -> false) s

let int ~what sexp =
  match sexp.form with
  | Atom s when is_decimal s -> (
    match int_of_string_opt s with
    | Some n -> n
    | None -> expected sexp ("a decimal " ^ what ^ " that fits in an int"))
  | Atom _ | String _ | List _ -> expected sexp ("a decimal " ^ what)

let int_in ~what ~max sexp =
  let n = int ~what sexp in
  if n > max
  then fail_at sexp "Expected a decimal %s in [0, %d], got %d" what max n
  else n

let unsigned_int64 ~what sexp =
  match sexp.form with
  | Atom s when is_decimal s -> (
    match Int64.of_string_opt ("0u" ^ s) with
    | Some n -> n
    | None -> expected sexp ("a decimal " ^ what ^ " below 2^64"))
  | Atom _ | String _ | List _ -> expected sexp ("a decimal " ^ what)

let string ~what sexp =
  match sexp.form with
  | String s -> s
  | Atom _ | List _ -> expected sexp ("a quoted " ^ what)

let ty_names =
  [ "obj", Object;
    "tobj", Tobject;
    "tagged", Tagged;
    "lcErased", Erased;
    "lcVoid", Void;
    "UInt8", Uint8;
    "UInt16", Uint16;
    "UInt32", Uint32;
    "UInt64", Uint64;
    "USize", Usize;
    "Float", Float;
    "Float32", Float32 ]

let ty_name ty =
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

let ty sexp =
  let name = string ~what:"type" sexp in
  match List.assoc_opt name ty_names with
  | Some ty -> ty
  | None ->
    fail_at sexp "Unknown type %S; expected one of %s" name
      (String.concat ", " (List.map fst ty_names))

let ty_is_void ty =
  match ty with
  | Void -> true
  | Object | Tobject | Tagged | Erased | Uint8 | Uint16 | Uint32 | Uint64
  | Usize | Float | Float32 ->
    false

(** Whether a literal of type [literal] may be bound to a variable of type
    [variable]. A scalar literal has the type of its variable. Any other literal
    is an object, which a variable of any type of boxed values can contain. *)
let literal_fits ~literal ~variable =
  match literal, variable with
  | ( (Object | Tobject | Tagged | Erased | Void),
      (Object | Tobject | Tagged | Erased | Void) )
  | Uint8, Uint8
  | Uint16, Uint16
  | Uint32, Uint32
  | Uint64, Uint64
  | Usize, Usize
  | Float, Float
  | Float32, Float32 ->
    true
  | ( ( Object | Tobject | Tagged | Erased | Void | Uint8 | Uint16 | Uint32
      | Uint64 | Usize | Float | Float32 ),
      _ ) ->
    false

let lit_ty lit =
  match lit with
  | Nat _ | Str _ | Bytes _ -> Object
  | U8 _ -> Uint8
  | U16 _ -> Uint16
  | U32 _ -> Uint32
  | U64 _ -> Uint64
  | Usize_lit _ -> Usize
  | F64 _ -> Float
  | F32 _ -> Float32

let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")

let ctor_is_block (ctor : ctor) =
  ctor.size > 0 || ctor.usize > 0 || ctor.ssize > 0

(* The table of inductive types *)

module String_map = Misc.Stdlib.String.Map
module String_set = Misc.Stdlib.String.Set

let scalar_width ty =
  match ty with
  | Uint8 -> Some 1
  | Uint16 -> Some 2
  | Uint32 | Float32 -> Some 4
  | Uint64 | Float -> Some 8
  | Object | Tobject | Tagged | Erased | Void | Usize -> None

(** The scalars, in increasing order of offset, if they fit in [ssize] bytes
    without overlapping. *)
let sorted_scalars sexp ~ssize scalars =
  let sorted =
    List.sort
      (fun (offset1, _) (offset2, _) -> Int.compare offset1 offset2)
      scalars
  in
  ignore
    (List.fold_left
       (fun next (offset, ty) ->
         match scalar_width ty with
         | None ->
           fail_at sexp
             "Scalar field at byte %d has type %s; expected UInt8, UInt16, \
              UInt32, UInt64, Float or Float32"
             offset (ty_name ty)
         | Some width ->
           if offset < next || offset + width > ssize
           then
             fail_at sexp
               "Scalar field at byte %d (%s) overlaps another or lies outside \
                the %d bytes of scalars"
               offset (ty_name ty) ssize
           else offset + width)
       0 sorted
      : int);
  sorted

let ctor ~position sexp =
  match sexp.form with
  | List
      [ { form = Atom "ctor"; _ };
        name;
        cidx;
        size;
        usize;
        ssize;
        { form = List ({ form = Atom "scalars"; _ } :: scalars); _ } ] ->
    let scalars =
      List.map
        (fun sexp ->
          match sexp.form with
          | List [offset; t] -> int ~what:"byte offset" offset, ty t
          | Atom _ | String _ | List _ ->
            expected sexp "(byte-offset \"scalar-type\")")
        scalars
    in
    let ctor =
      { ctor_name = string ~what:"constructor name" name;
        cidx = int ~what:"constructor index" cidx;
        size = int ~what:"number of object fields" size;
        usize = int ~what:"number of word-sized scalars" usize;
        ssize = int ~what:"number of bytes of scalars" ssize;
        scalars
      }
    in
    if ctor.cidx <> position
    then
      fail_at cidx "Constructor %s has index %d; expected %d, its position"
        (display_name ctor.ctor_name)
        ctor.cidx position;
    { ctor with scalars = sorted_scalars sexp ~ssize:ctor.ssize scalars }
  | Atom _ | String _ | List _ ->
    expected sexp "(ctor \"name\" index size usize ssize (scalars ...))"

(** The greatest number of values that an OxCaml block can have before its
    scalars. The header of such a block stores that number plus one in eight
    bits. *)
let max_values_before_scalars = 254

let inductive sexp name ctors =
  let type_name = string ~what:"type name" name in
  let ctors = List.mapi (fun position -> ctor ~position) ctors in
  let blocks = List.length (List.filter ctor_is_block ctors) in
  if blocks > Config.max_tag + 1
  then
    fail_at sexp
      "Type %s has %d constructors with fields; at most %d are supported"
      (display_name type_name) blocks (Config.max_tag + 1);
  List.iter
    (fun (ctor : ctor) ->
      if
        (ctor.usize > 0 || ctor.ssize > 0)
        && ctor.size > max_values_before_scalars
      then
        fail_at sexp
          "Constructor %s of type %s has scalar fields and %d object fields; \
           at most %d object fields are supported in a constructor with scalar \
           fields"
          (display_name ctor.ctor_name)
          (display_name type_name) ctor.size max_values_before_scalars)
    ctors;
  { type_name; ctors }

(* Declarations *)

(** The tables of the entities that the code of a declaration may refer to. *)
type tables =
  { signatures : binder list String_map.t;
        (** The parameters of the declarations of the file. *)
    boxed_only : String_set.t;
        (** The declarations that take and return only boxed values. *)
    missing_names : String_set.t;
    ctors : ctor String_map.t;
    ctor_types : string String_map.t;  (** The type of each constructor. *)
    inductives : inductive String_map.t
  }

(** The state used while reading the code of a declaration. *)
type decl_state =
  { tables : tables;
    bound : (var, unit) Hashtbl.t;
        (** The variables and join points bound so far. *)
    allocated : (var, ctor) Hashtbl.t;
        (** The variables bound to a new constructor object. *)
    usets : (var * int, unit) Hashtbl.t;
    ssets : (var * int, unit) Hashtbl.t
        (** The scalar fields set so far, by variable and field or byte offset.
        *)
  }

let var sexp = int ~what:"variable" sexp

let bind st sexp var =
  if Hashtbl.mem st.bound var
  then fail_at sexp "Variable %d is bound twice in this declaration" var
  else Hashtbl.add st.bound var ()

let binder ~var ~hint ~ty:t =
  { var = int ~what:"variable" var;
    hint = string ~what:"name hint" hint;
    ty = ty t
  }

let param sexp =
  match sexp.form with
  | List [var; hint; t] -> binder ~var ~hint ~ty:t
  | Atom _ | String _ | List _ -> expected sexp "(ID \"hint\" \"type\")"

let arg sexp =
  match sexp.form with
  | Atom "erased" -> Erased_arg
  | Atom _ | String _ | List _ -> (
    match var sexp with
    | var -> Var var
    | exception Error_at _ -> expected sexp "a variable or erased")

let find_ctor st sexp name =
  match String_map.find_opt name st.tables.ctors with
  | Some ctor -> ctor
  | None ->
    fail_at sexp "Unknown constructor %s: no type of the file has it"
      (display_name name)

let check_type st sexp name =
  if not (String_map.mem name st.tables.inductives)
  then fail_at sexp "Unknown type %s: not in the file" (display_name name)

(** The parameters of a declaration that the code applies, or [None] if Lean
    provided no code for it. *)
let callee st sexp name =
  match String_map.find_opt name st.tables.signatures with
  | Some params -> Some params
  | None ->
    if String_set.mem name st.tables.missing_names
    then None
    else
      fail_at sexp
        "Unknown declaration %s: neither declared nor listed as missing"
        (display_name name)

let value_grammar op =
  match op with
  | "nat" -> Some "(nat \"decimal\")"
  | "str" -> Some "(str \"string\")"
  | "bytes" -> Some "(bytes \"bytes\")"
  | "u8" | "u16" | "u32" | "u64" | "usize" | "f64" | "f32" ->
    Some ("(" ^ op ^ " decimal)")
  | "erased" -> Some "(erased)"
  | "ap" -> Some "(ap closure arg ...)"
  | "mk" -> Some "(mk \"constructor\" arg ...)"
  | "object" -> Some "(object tag arg ...)"
  | "oproj" | "uproj" -> Some ("(" ^ op ^ " field var)")
  | "sproj" -> Some "(sproj base byte-offset var)"
  | "ctoridx" -> Some "(ctoridx \"type\" var (fap ...))"
  | "fap" | "pap" -> Some ("(" ^ op ^ " \"declaration\" arg ...)")
  | "box" -> Some "(box \"type\" var)"
  | "unbox" -> Some "(unbox var)"
  | _ -> None

let rec value st sexp =
  match sexp.form with
  | List ({ form = Atom op; _ } :: operands) -> (
    match op, operands with
    | "nat", [n] ->
      let digits = string ~what:"natural number" n in
      if not (is_decimal digits) then expected n "a quoted decimal number";
      Lit (Nat digits)
    | "str", [s] -> Lit (Str (string ~what:"string" s))
    | "bytes", [s] -> Lit (Bytes (string ~what:"byte array" s))
    | "u8", [n] -> Lit (U8 (int_in ~what:"UInt8" ~max:0xff n))
    | "u16", [n] -> Lit (U16 (int_in ~what:"UInt16" ~max:0xffff n))
    | "u32", [n] -> Lit (U32 (int_in ~what:"UInt32" ~max:0xffff_ffff n))
    | "u64", [n] -> Lit (U64 (unsigned_int64 ~what:"UInt64" n))
    | "usize", [n] -> Lit (Usize_lit (unsigned_int64 ~what:"USize" n))
    | "f64", [n] -> Lit (F64 (unsigned_int64 ~what:"Float bits" n))
    | "f32", [n] ->
      Lit (F32 (Int32.of_int (int_in ~what:"Float32 bits" ~max:0xffff_ffff n)))
    | "erased", [] -> Erased_value
    | "ap", [f] ->
      fail_at sexp
        "Application of closure %d to no arguments; expected at least one"
        (var f)
    | "ap", f :: args -> Ap (var f, List.map arg args)
    | "mk", c :: args ->
      let name = string ~what:"constructor" c in
      let args = List.map arg args in
      let ctor = find_ctor st c name in
      if List.compare_length_with args ctor.size <> 0
      then
        fail_at sexp "Constructor %s has %s; got %d" (display_name name)
          (plural ctor.size "object field")
          (List.length args);
      Mk (name, args)
    | "object", tag :: args ->
      Plain_object
        (int_in ~what:"tag" ~max:Config.max_tag tag, List.map arg args)
    | "oproj", [i; x] -> Oproj (int ~what:"field index" i, var x)
    | "uproj", [i; x] -> Uproj (int ~what:"field index" i, var x)
    | "sproj", [base; offset; x] ->
      ignore (int ~what:"base" base : int);
      Sproj (int ~what:"byte offset" offset, var x)
    | "ctoridx", [type_sexp; x; call] -> (
      let type_name = string ~what:"type name" type_sexp in
      check_type st type_sexp type_name;
      let x' = var x in
      match value st call with
      | Fap (_, args)
        when match List.rev args with
             | Var last :: _ -> Int.equal last x'
             | Erased_arg :: _ | [] -> false ->
        Ctor_index (type_name, x')
      | Fap _ | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _
      | Uproj _ | Sproj _ | Pap _ | Box _ | Unbox _ | Ctor_index _ ->
        fail_at call "Expected a call whose last argument is %d, got %a" x'
          print_sexp call)
    | "fap", f :: args -> (
      let name = string ~what:"declaration" f in
      let args = List.map arg args in
      match callee st f name with
      | Some params when List.compare_lengths params args <> 0 ->
        fail_at sexp "Call to %s expects %s, got %d" (display_name name)
          (plural (List.length params) "argument")
          (List.length args)
      | Some _ | None -> Fap (name, args))
    | "pap", f :: args -> (
      let name = string ~what:"declaration" f in
      let args = List.map arg args in
      match callee st f name with
      | Some params when List.compare_lengths args params >= 0 ->
        fail_at sexp
          "Partial application of %s to %s; it has %s, so expected fewer"
          (display_name name)
          (plural (List.length args) "argument")
          (plural (List.length params) "parameter")
      | Some _ when not (String_set.mem name st.tables.boxed_only) ->
        fail_at sexp
          "Partial application of %s, which takes or returns unboxed values; \
           expected a function that takes and returns boxed values"
          (display_name name)
      | Some _ | None -> Pap (name, args))
    | "box", [t; x] -> Box (ty t, var x)
    | "unbox", [x] -> Unbox (var x)
    | _, _ -> (
      match value_grammar op with
      | Some grammar -> expected sexp grammar
      | None -> expected sexp "a value"))
  | Atom _ | String _ | List _ -> expected sexp "a value"

let check_uset st sexp x index =
  match Hashtbl.find_opt st.allocated x with
  | None ->
    fail_at sexp "uset of variable %d, which is not bound to a new constructor"
      x
  | Some ctor ->
    if index < ctor.size || index >= ctor.size + ctor.usize
    then
      fail_at sexp
        "uset of field %d of %s, whose word-sized scalars are fields %d to %d"
        index
        (display_name ctor.ctor_name)
        ctor.size
        (ctor.size + ctor.usize - 1);
    if Hashtbl.mem st.usets (x, index)
    then fail_at sexp "Field %d of variable %d is set twice" index x;
    Hashtbl.add st.usets (x, index) ()

let check_sset st sexp x ~base ~offset ~ty:t =
  match Hashtbl.find_opt st.allocated x with
  | None ->
    fail_at sexp "sset of variable %d, which is not bound to a new constructor"
      x
  | Some ctor ->
    if base <> ctor.size + ctor.usize
    then
      fail_at sexp "sset of %s with base %d; expected %d"
        (display_name ctor.ctor_name)
        base (ctor.size + ctor.usize);
    (match List.assoc_opt offset ctor.scalars with
    | Some t' when String.equal (ty_name t) (ty_name t') -> ()
    | Some _ | None ->
      fail_at sexp "%s has no scalar of type %s at byte %d"
        (display_name ctor.ctor_name)
        (ty_name t) offset);
    if Hashtbl.mem st.ssets (x, offset)
    then
      fail_at sexp "The scalar at byte %d of variable %d is set twice" offset x;
    Hashtbl.add st.ssets (x, offset) ()

let code_grammar op =
  match op with
  | "let" -> Some "(let ID \"hint\" \"type\" value code)"
  | "uset" -> Some "(uset var field var code)"
  | "sset" -> Some "(sset var base byte-offset var \"type\" code)"
  | "jp" -> Some "(jp ID (params) code code)"
  | "jmp" -> Some "(jmp ID arg ...)"
  | "cases" -> Some "(cases var [\"type\"] alternative ...)"
  | "ret" -> Some "(ret var)"
  | "unreach" -> Some "(unreach)"
  | _ -> None

(* A chain of instructions is nested one level deeper for each instruction, so
   it is read with a loop. *)
let rec code st sexp =
  let rec chain instructions sexp =
    match sexp.form with
    | List [{ form = Atom "let"; _ }; var; hint; t; v; k] ->
      let binder = binder ~var ~hint ~ty:t in
      bind st var binder.var;
      let value = value st v in
      (match value with
      | Lit lit
        when not (literal_fits ~literal:(lit_ty lit) ~variable:binder.ty) ->
        fail_at v "Literal of type %s bound to variable %d of type %s"
          (ty_name (lit_ty lit))
          binder.var (ty_name binder.ty)
      | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
      | Sproj _ | Fap _ | Pap _ | Box _ | Unbox _ | Ctor_index _ ->
        ());
      (match value with
      | Mk (name, _) ->
        Hashtbl.replace st.allocated binder.var
          (String_map.find name st.tables.ctors)
      | Lit _ | Erased_value | Ap _ | Plain_object _ | Oproj _ | Uproj _
      | Sproj _ | Fap _ | Pap _ | Box _ | Unbox _ | Ctor_index _ ->
        ());
      chain ((fun k -> Let (binder, value, k)) :: instructions) k
    | List [{ form = Atom "uset"; _ }; x; i; y; k] ->
      let x = var x and index = int ~what:"field" i and y = var y in
      check_uset st sexp x index;
      chain ((fun k -> Uset (x, index, y, k)) :: instructions) k
    | List [{ form = Atom "sset"; _ }; x; base; offset; y; t; k] ->
      let x = var x
      and base = int ~what:"base" base
      and offset = int ~what:"byte offset" offset
      and y = var y in
      check_sset st sexp x ~base ~offset ~ty:(ty t);
      chain ((fun k -> Sset (x, offset, y, k)) :: instructions) k
    | Atom _ | String _ | List _ ->
      List.fold_left
        (fun k instruction -> instruction k)
        (final st sexp) instructions
  in
  chain [] sexp

and final st sexp =
  match sexp.form with
  | List [{ form = Atom "jp"; _ }; j; { form = List params; _ }; body; k] ->
    let j' = var j in
    bind st j j';
    let params =
      List.map
        (fun sexp ->
          let param = param sexp in
          bind st sexp param.var;
          param)
        params
    in
    Jp (j', params, code st body, code st k)
  | List ({ form = Atom "jmp"; _ } :: j :: args) ->
    Jmp (var j, List.map arg args)
  | List
      ({ form = Atom "cases"; _ }
      :: x
      :: ({ form = String type_name; _ } as type_sexp)
      :: alts) ->
    check_type st type_sexp type_name;
    Cases (var x, Some type_name, alternatives st (Some type_name) alts)
  | List ({ form = Atom "cases"; _ } :: x :: alts) ->
    Cases (var x, None, alternatives st None alts)
  | List [{ form = Atom "ret"; _ }; x] -> Ret (var x)
  | List [{ form = Atom "unreach"; _ }] -> Unreach
  | List ({ form = Atom op; _ } :: _) when Option.is_some (code_grammar op) ->
    expected sexp (Option.get (code_grammar op))
  | Atom _ | String _ | List _ -> expected sexp "code"

and alternatives st type_name alts =
  let alts, (_ : String_set.t), (_ : bool) =
    List.fold_left
      (fun (alts, seen, has_default) alt ->
        match alt.form with
        | List [{ form = Atom "alt"; _ }; c; k] ->
          let name = string ~what:"constructor" c in
          if String_set.mem name seen
          then
            fail_at alt "Second alternative for %s in this match"
              (display_name name);
          ignore (find_ctor st c name : ctor);
          (match String_map.find_opt name st.tables.ctor_types, type_name with
          | Some ctor_type, Some type_name
            when not (String.equal ctor_type type_name) ->
            fail_at alt "Alternative %s is a constructor of %s, not of %s"
              (display_name name) (display_name ctor_type)
              (display_name type_name)
          | (Some _ | None), _ -> ());
          Alt (name, code st k) :: alts, String_set.add name seen, has_default
        | List [{ form = Atom "default"; _ }; k] ->
          if has_default then fail_at alt "Second default in this match";
          Default (code st k) :: alts, seen, true
        | Atom _ | String _ | List _ ->
          expected alt "(alt \"constructor\" code) or (default code)")
      ([], String_set.empty, false)
      alts
  in
  List.rev alts

let location sexp =
  match sexp.form with
  | List [{ form = Atom "noloc"; _ }] -> None
  | List [{ form = Atom "loc"; _ }; file; line; column; end_line; end_column] ->
    Some
      { file = string ~what:"file name" file;
        line = int ~what:"line" line;
        column = int ~what:"column" column;
        end_line = int ~what:"line" end_line;
        end_column = int ~what:"column" end_column
      }
  | Atom _ | String _ | List _ ->
    expected sexp "(noloc) or (loc \"file\" line column end-line end-column)"

let inline_attribute sexp =
  match sexp.form with
  | Atom "default" -> Default_inline
  | Atom "inline" -> Inline
  | Atom "noinline" -> Noinline
  | Atom "macro_inline" -> Macro_inline
  | Atom "inline_if_reduce" -> Inline_if_reduce
  | Atom "always_inline" -> Always_inline
  | Atom _ | String _ | List _ ->
    expected sexp
      "default, inline, noinline, macro_inline, inline_if_reduce or \
       always_inline"

(** Runs [f], adding the name of the declaration to its errors. *)
let in_declaration_at name f =
  try f ()
  with Error_at (start, stop, msg) ->
    raise
      (Error_at
         ( start,
           stop,
           Printf.sprintf "In declaration %s: %s" (display_name name) msg ))

(** A declaration whose body has not been read yet. *)
type decl_header =
  { header : decl;
    body_sexp : sexp;
    decl_sexp : sexp
  }

let decl_header sexp name root params result loc inline body =
  let name = string ~what:"declaration name" name in
  in_declaration_at name @@ fun () ->
  let is_root =
    match root.form with
    | Atom "root" -> true
    | Atom "dep" -> false
    | Atom _ | String _ | List _ -> expected root "root or dep"
  in
  { header =
      { name;
        is_root;
        params = List.map param params;
        result = ty result;
        loc = location loc;
        inline = inline_attribute inline;
        body = Code Unreach
      };
    body_sexp = body;
    decl_sexp = sexp
  }

let body st (decl : decl) sexp =
  let no_parameters what =
    match decl.params with
    | [] -> ()
    | _ :: _ ->
      fail_at sexp "%s must have no parameters, got %d" what
        (List.length decl.params)
  in
  match sexp.form with
  | List [{ form = Atom "code"; _ }; c] -> Code (code st c)
  | List [{ form = Atom "once"; _ }; c] ->
    no_parameters "A closed term";
    Once (code st c)
  | List [{ form = Atom "extern"; _ }; name] ->
    Extern (string ~what:"C name" name)
  | List [{ form = Atom "init"; _ }; f] ->
    no_parameters "A declaration computed by an initialiser";
    let name = string ~what:"declaration" f in
    (match callee st f name with
    | Some params when List.compare_length_with params 1 <> 0 ->
      fail_at f
        "The initialiser %s must take one parameter (the IO world); it has %d"
        (display_name name) (List.length params)
    | Some _ | None -> ());
    Init name
  | List [{ form = Atom "import"; _ }; unit_name] ->
    Import (string ~what:"unit name" unit_name)
  | List [{ form = Atom "extern-inline"; _ }; pattern] ->
    Extern_unsupported
      ("uses the inline C pattern "
      ^ string ~what:"C pattern" pattern
      ^ "; only named externs are supported")
  | List [{ form = Atom "extern-opaque"; _ }] ->
    Extern_unsupported "is an extern without a name"
  | Atom _ | String _ | List _ ->
    expected sexp
      "(code code), (once code), (extern \"name\"), (init \"declaration\"), \
       (import \"unit\"), (extern-inline \"pattern\") or (extern-opaque)"

let is_boxed_only (decl : decl) =
  (not (ty_is_scalar decl.result))
  && List.for_all
       (fun (param : binder) ->
         not (ty_is_scalar param.ty || ty_is_void param.ty))
       decl.params

(** Adds [name] to [seen]. Fails if [name] is already present, reporting the
    line of the earlier occurrence. *)
let add_new ~line_of ~what sexp name seen =
  match String_map.find_opt name seen with
  | Some (earlier : sexp) ->
    fail_at sexp "%s %s is given twice; first at line %d" what
      (display_name name) (line_of earlier.start)
  | None -> String_map.add name sexp seen

let read_items ~file ~module_name ~line_of items =
  let headers, inductives, init_order, missing =
    List.fold_left
      (fun (headers, inductives, init_order, missing) sexp ->
        match sexp.form with
        | List
            [ { form = Atom "decl"; _ };
              name;
              root;
              { form = List params; _ };
              result;
              loc;
              inline;
              body ] ->
          ( decl_header sexp name root params result loc inline body :: headers,
            inductives,
            init_order,
            missing )
        | List ({ form = Atom "inductive"; _ } :: name :: ctors) ->
          ( headers,
            (sexp, inductive sexp name ctors) :: inductives,
            init_order,
            missing )
        | List ({ form = Atom "init-order"; _ } :: names) -> (
          match init_order with
          | Some _ -> fail_at sexp "Second init-order; expected one at most"
          | None -> headers, inductives, Some names, missing)
        | List [{ form = Atom "missing"; _ }; name] ->
          headers, inductives, init_order, name :: missing
        | Atom _ | String _ | List _ ->
          expected sexp
            "(decl ...), (inductive ...), (init-order ...) or (missing ...)")
      ([], [], None, []) items
  in
  let headers = List.rev headers in
  let inductives = List.rev inductives in
  let declared =
    List.fold_left
      (fun seen { header; decl_sexp; _ } ->
        add_new ~line_of ~what:"Declaration" decl_sexp header.name seen)
      String_map.empty headers
  in
  let missing =
    List.map
      (fun sexp ->
        let name = string ~what:"declaration name" sexp in
        if String_map.mem name declared
        then
          fail_at sexp "Declaration %s is both declared and missing"
            (display_name name);
        sexp, name)
      (List.rev missing)
  in
  let (_ : sexp String_map.t) =
    List.fold_left
      (fun seen (sexp, name) ->
        add_new ~line_of ~what:"Missing declaration" sexp name seen)
      String_map.empty missing
  in
  let (_ : sexp String_map.t), (_ : sexp String_map.t) =
    List.fold_left
      (fun (types, ctors) (sexp, (inductive : inductive)) ->
        ( add_new ~line_of ~what:"Type" sexp inductive.type_name types,
          List.fold_left
            (fun ctors (ctor : ctor) ->
              add_new ~line_of ~what:"Constructor" sexp ctor.ctor_name ctors)
            ctors inductive.ctors ))
      (String_map.empty, String_map.empty)
      inductives
  in
  let inductives = List.map snd inductives in
  let tables =
    { signatures =
        List.fold_left
          (fun map { header; _ } ->
            String_map.add header.name header.params map)
          String_map.empty headers;
      boxed_only =
        List.fold_left
          (fun set { header; _ } ->
            if is_boxed_only header then String_set.add header.name set else set)
          String_set.empty headers;
      missing_names = String_set.of_list (List.map snd missing);
      ctors =
        List.fold_left
          (fun map (inductive : inductive) ->
            List.fold_left
              (fun map (ctor : ctor) -> String_map.add ctor.ctor_name ctor map)
              map inductive.ctors)
          String_map.empty inductives;
      ctor_types =
        List.fold_left
          (fun map (inductive : inductive) ->
            List.fold_left
              (fun map (ctor : ctor) ->
                String_map.add ctor.ctor_name inductive.type_name map)
              map inductive.ctors)
          String_map.empty inductives;
      inductives =
        List.fold_left
          (fun map (inductive : inductive) ->
            String_map.add inductive.type_name inductive map)
          String_map.empty inductives
    }
  in
  let decls =
    List.map
      (fun { header; body_sexp; decl_sexp } ->
        let st =
          { tables;
            bound = Hashtbl.create 16;
            allocated = Hashtbl.create 16;
            usets = Hashtbl.create 16;
            ssets = Hashtbl.create 16
          }
        in
        in_declaration_at header.name (fun () ->
            List.iter
              (fun (param : binder) -> bind st decl_sexp param.var)
              header.params;
            { header with body = body st header body_sexp }))
      headers
  in
  let init_order =
    match init_order with
    | None -> []
    | Some names ->
      let (_ : sexp String_map.t) =
        List.fold_left
          (fun seen sexp ->
            let name = string ~what:"declaration name" sexp in
            if not (String_map.mem name declared)
            then
              fail_at sexp "init-order names %s, which is not declared"
                (display_name name);
            add_new ~line_of ~what:"Initialised declaration" sexp name seen)
          String_map.empty names
      in
      List.map (string ~what:"declaration name") names
  in
  { file;
    module_name;
    decls;
    inductives;
    init_order;
    missing = List.map snd missing
  }

let format_version = "8"

(** The source location of the text of [contents] between two offsets. *)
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

let read_file file =
  let contents =
    report_errors ~file (fun () ->
        try In_channel.with_open_bin file In_channel.input_all
        with Sys_error msg -> error "%s" msg)
  in
  let line_of offset =
    (location_in ~file contents ~start:offset ~stop:offset).loc_start.pos_lnum
  in
  let header = Printf.sprintf "(lcnf %s \"module\")" format_version in
  let reexport = "re-export it with the exporter of this compiler" in
  match
    report_errors ~file (fun () ->
        match parse_sexps contents with
        | { form =
              List
                [ { form = Atom "lcnf"; _ };
                  ({ form = Atom version; _ } as version_sexp);
                  module_name ];
            _
          }
          :: items ->
          if not (String.equal version format_version)
          then
            fail_at version_sexp
              "This file is in version %s of the LCNF format, but this \
               compiler reads version %s: %s"
              version format_version reexport;
          read_items ~file
            ~module_name:(string ~what:"module name" module_name)
            ~line_of items
        | first :: _ ->
          fail_at first "Expected %s, got %a: %s" header print_sexp first
            reexport
        | [] -> fail_between 0 0 "Expected %s, got an empty file" header)
  with
  | t -> t
  | exception Error_at (start, stop, msg) ->
    Location.raise_errorf
      ~loc:(location_in ~file contents ~start ~stop)
      "%s" msg
