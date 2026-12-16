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
  | F64 of int64  (** A [Float], by its bits. *)
  | F32 of int32  (** A [Float32], by its bits. *)

type value =
  | Lit of lit
  | Erased_value
  | Ap of var * arg list
  | Mk of string * arg list
  | Plain_object of int * arg list
  | Oproj of int * var * string option
  | Uproj of int * var * string option
  | Sproj of int * var * string option
  | Fap of string * arg list
  | Pap of string * arg list
  | Box of ty * var
  | Unbox of var
  | Ctor_index of string * var
  | Unsupported_value of string

type code =
  | Let of binder * value * code
  | Jp of var * binder list * code * code
  | Jmp of var * arg list
  | Cases of var * string option * alt list
  | Ret of var
  | Unreach
  | Uset of var * int * var * code
  | Sset of var * int * var * code
  | Unsupported of string

and alt =
  | Alt of string * code
  | Default of code

type body =
  | Code of code
  | Once of code
      (** A closed term that Lean moved out of the declarations that use it: a
          constant whose computation has no effects, and which need not be
          computed unless it is used. *)
  | Extern of string
  | Init of string
  | Import of string
  | Extern_unsupported of string

(** A source range: lines are counted from 1, columns from 0. *)
type location =
  { file : string;
    line : int;
    column : int;
    end_line : int;
    end_column : int
  }

(** Lean's inlining attributes. *)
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
        (** For a declaration made by the Lean compiler, that of the declaration
            it derives from. *)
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

let ty_is_scalar = function
  | Object | Tobject | Tagged | Erased | Void -> false
  | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float | Float32 -> true

(* S-expressions *)

type sexp =
  | Atom of string
  | String of string
  | List of sexp list

exception Error of string

let error fmt = Format.kasprintf (fun msg -> raise (Error msg)) fmt

let report_errors ~file f =
  match f () with
  | result -> result
  | exception Error msg ->
    Location.raise_errorf ~loc:(Location.in_file file) "%s" msg

let fail fmt = error ("malformed LCNF: " ^^ fmt)

let line_of_offset s offset =
  let line = ref 1 in
  String.iteri (fun i c -> if i < offset && Char.equal c '\n' then incr line) s;
  !line

let hex_value c =
  match c with
  | '0' .. '9' -> Char.code c - Char.code '0'
  | 'a' .. 'f' -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' -> Char.code c - Char.code 'A' + 10
  | _ -> fail "bad hex digit %c" c

(** The top-level s-expressions of [s], each with the offset it starts at. The
    nesting depth of the input does not bound the stack used. *)
let parse_sexps (s : string) : (int * sexp) list =
  let len = String.length s in
  let fail_at i msg =
    fail "%s at line %d (offset %d)" msg (line_of_offset s i) i
  in
  let rec skip i =
    if i < len
    then match s.[i] with ' ' | '\n' | '\t' | '\r' -> skip (i + 1) | _ -> i
    else i
  in
  let string_lit start =
    let buf = Buffer.create 16 in
    let rec go i =
      if i >= len
      then fail_at start "unterminated string starting"
      else
        match s.[i] with
        | '"' -> String (Buffer.contents buf), i + 1
        | '\\' when i + 1 < len -> (
          match s.[i + 1] with
          | 'x' when i + 3 < len ->
            Buffer.add_char buf
              (Char.chr ((hex_value s.[i + 2] * 16) + hex_value s.[i + 3]));
            go (i + 4)
          | c ->
            Buffer.add_char buf c;
            go (i + 2))
        | c ->
          Buffer.add_char buf c;
          go (i + 1)
    in
    go (start + 1)
  in
  let atom i =
    let rec go j =
      if j < len
      then
        match s.[j] with
        | ' ' | '\n' | '\t' | '\r' | '(' | ')' | '"' -> j
        | _ -> go (j + 1)
      else j
    in
    let j = go i in
    Atom (String.sub s i (j - i)), j
  in
  (* [items] holds the elements read so far of the innermost open list, last
     first; [enclosing] those of the lists around it, with the offsets of their
     opening parentheses; [starts] the offsets of the top-level items. *)
  let rec go i ~starts ~enclosing ~items =
    let i = skip i in
    let starts =
      match enclosing with
      | [] when i < len -> i :: starts
      | [] | _ :: _ -> starts
    in
    if i >= len
    then
      match enclosing with
      | [] -> List.combine (List.rev starts) (List.rev items)
      | (opening, _) :: _ -> fail_at opening "missing ')' for the '('"
    else
      match s.[i], enclosing with
      | '(', _ ->
        go (i + 1) ~starts ~enclosing:((i, items) :: enclosing) ~items:[]
      | ')', [] -> fail_at i "unexpected ')'"
      | ')', (_, outer) :: enclosing ->
        go (i + 1) ~starts ~enclosing ~items:(List (List.rev items) :: outer)
      | '"', _ ->
        let item, i = string_lit i in
        go i ~starts ~enclosing ~items:(item :: items)
      | _, _ ->
        let item, i = atom i in
        go i ~starts ~enclosing ~items:(item :: items)
  in
  go 0 ~starts:[] ~enclosing:[] ~items:[]

(** Prints the outline of an s-expression. *)
let rec print_sexp_to_depth depth ppf = function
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

let int = function
  | Atom s -> (
    match int_of_string_opt s with
    | Some n -> n
    | None -> fail "expected an integer, got %s" s)
  | (String _ | List _) as sexp ->
    fail "expected an integer, got %a" print_sexp sexp

let unsigned_int64 = function
  | Atom s -> (
    match Int64.of_string_opt ("0u" ^ s) with
    | Some n -> n
    | None -> fail "expected an unsigned 64-bit integer, got %s" s)
  | (String _ | List _) as sexp ->
    fail "expected an integer, got %a" print_sexp sexp

let string = function
  | String s -> s
  | (Atom _ | List _) as sexp ->
    fail "expected a string, got %a" print_sexp sexp

let ty sexp =
  match string sexp with
  | "obj" -> Object
  | "tobj" -> Tobject
  | "tagged" -> Tagged
  | "lcErased" -> Erased
  | "lcVoid" -> Void
  | "UInt8" -> Uint8
  | "UInt16" -> Uint16
  | "UInt32" -> Uint32
  | "UInt64" -> Uint64
  | "USize" -> Usize
  | "Float" -> Float
  | "Float32" -> Float32
  | s -> fail "unknown type %s" s

let arg = function
  | Atom "erased" -> Erased_arg
  | (Atom _ | String _ | List _) as sexp -> Var (int sexp)

let param = function
  | List [var; hint; t] -> { var = int var; hint = string hint; ty = ty t }
  | (Atom _ | String _ | List _) as sexp ->
    fail "bad parameter %a" print_sexp sexp

let ctor = function
  | List
      [ Atom "ctor";
        name;
        cidx;
        size;
        usize;
        ssize;
        List (Atom "scalars" :: scalars) ] ->
    let scalars =
      List.map
        (function
          | List [offset; t] -> int offset, ty t
          | (Atom _ | String _ | List _) as sexp ->
            fail "bad scalar field %a" print_sexp sexp)
        scalars
    in
    { ctor_name = string name;
      cidx = int cidx;
      size = int size;
      usize = int usize;
      ssize = int ssize;
      scalars
    }
  | (Atom _ | String _ | List _) as sexp ->
    fail "bad constructor %a" print_sexp sexp

let ctor_name = function
  | [] -> None
  | [name] -> Some (string name)
  | _ :: _ :: _ as sexps ->
    fail "bad constructor name %a" print_sexp (List sexps)

let value = function
  | List [Atom "nat"; n] -> Lit (Nat (string n))
  | List [Atom "str"; s] -> Lit (Str (string s))
  | List [Atom "u8"; n] -> Lit (U8 (int n))
  | List [Atom "u16"; n] -> Lit (U16 (int n))
  | List [Atom "u32"; n] -> Lit (U32 (int n))
  | List [Atom "u64"; n] -> Lit (U64 (unsigned_int64 n))
  | List [Atom "usize"; n] -> Lit (Usize_lit (unsigned_int64 n))
  | List [Atom "f64"; n] -> Lit (F64 (unsigned_int64 n))
  | List [Atom "f32"; n] -> Lit (F32 (Int32.of_int (int n)))
  | List [Atom "erased"] -> Erased_value
  | List (Atom "ap" :: f :: args) -> Ap (int f, List.map arg args)
  | List (Atom "mk" :: c :: args) -> Mk (string c, List.map arg args)
  | List (Atom "object" :: tag :: args) ->
    Plain_object (int tag, List.map arg args)
  | List (Atom "oproj" :: i :: x :: c) -> Oproj (int i, int x, ctor_name c)
  | List (Atom "uproj" :: i :: x :: c) -> Uproj (int i, int x, ctor_name c)
  | List (Atom "sproj" :: _ :: offset :: x :: c) ->
    Sproj (int offset, int x, ctor_name c)
  | List [Atom "ctoridx"; type_name; x; _] ->
    Ctor_index (string type_name, int x)
  | List (Atom "fap" :: f :: args) -> Fap (string f, List.map arg args)
  | List (Atom "pap" :: f :: args) -> Pap (string f, List.map arg args)
  | List [Atom "box"; t; x] -> Box (ty t, int x)
  | List [Atom "unbox"; x] -> Unbox (int x)
  | List [Atom "bytes"; s] -> Lit (Bytes (string s))
  | List [Atom "unsupported"] -> Unsupported_value "unexpected LCNF value"
  | (Atom _ | String _ | List _) as sexp -> fail "bad value %a" print_sexp sexp

(* A chain of instructions nests once for each of them, so it is read with a
   loop. *)
let rec code sexp =
  let rec chain instructions = function
    | List [Atom "let"; var; hint; t; v; k] ->
      let binder = { var = int var; hint = string hint; ty = ty t } in
      let value = value v in
      chain ((fun k -> Let (binder, value, k)) :: instructions) k
    | List [Atom "uset"; x; i; y; k] ->
      let x = int x and i = int i and y = int y in
      chain ((fun k -> Uset (x, i, y, k)) :: instructions) k
    | List [Atom "sset"; x; _; offset; y; _; k] ->
      let x = int x and offset = int offset and y = int y in
      chain ((fun k -> Sset (x, offset, y, k)) :: instructions) k
    | (Atom _ | String _ | List _) as last ->
      List.fold_left
        (fun k instruction -> instruction k)
        (final last) instructions
  in
  chain [] sexp

and final = function
  | List [Atom "jp"; j; List params; body; k] ->
    Jp (int j, List.map param params, code body, code k)
  | List (Atom "jmp" :: j :: args) -> Jmp (int j, List.map arg args)
  | List (Atom "cases" :: x :: String type_name :: alts) ->
    Cases (int x, Some type_name, List.map alt alts)
  | List (Atom "cases" :: x :: alts) -> Cases (int x, None, List.map alt alts)
  | List [Atom "ret"; x] -> Ret (int x)
  | List [Atom "unreach"] -> Unreach
  | List [Atom "unsupported"] -> Unsupported "unexpected LCNF code"
  | (Atom _ | String _ | List _) as sexp -> fail "bad code %a" print_sexp sexp

and alt = function
  | List [Atom "alt"; c; k] -> Alt (string c, code k)
  | List [Atom "default"; k] -> Default (code k)
  | List [Atom "unsupported"] -> Default (Unsupported "unexpected LCNF alt")
  | (Atom _ | String _ | List _) as sexp ->
    fail "bad alternative %a" print_sexp sexp

let body = function
  | List [Atom "code"; c] -> Code (code c)
  | List [Atom "once"; c] -> Once (code c)
  | List [Atom "extern"; name] -> Extern (string name)
  | List [Atom "init"; name] -> Init (string name)
  | List [Atom "import"; unit_name] -> Import (string unit_name)
  | List [Atom "extern-inline"; pattern] ->
    Extern_unsupported ("inline extern " ^ string pattern)
  | List [Atom "extern-opaque"] -> Extern_unsupported "opaque extern"
  | (Atom _ | String _ | List _) as sexp ->
    fail "bad declaration body %a" print_sexp sexp

let location = function
  | List [Atom "noloc"] -> None
  | List [Atom "loc"; file; line; column; end_line; end_column] ->
    Some
      { file = string file;
        line = int line;
        column = int column;
        end_line = int end_line;
        end_column = int end_column
      }
  | (Atom _ | String _ | List _) as sexp ->
    fail "bad location %a" print_sexp sexp

let inline_attribute = function
  | Atom "default" -> Default_inline
  | Atom "inline" -> Inline
  | Atom "noinline" -> Noinline
  | Atom "macro_inline" -> Macro_inline
  | Atom "inline_if_reduce" -> Inline_if_reduce
  | Atom "always_inline" -> Always_inline
  | (Atom _ | String _ | List _) as sexp ->
    fail "bad inline attribute %a" print_sexp sexp

let decl = function
  | List [Atom "decl"; name; Atom root; List params; result; loc; inline; b] ->
    Some
      { name = string name;
        is_root = String.equal root "root";
        params = List.map param params;
        result = ty result;
        loc = location loc;
        inline = inline_attribute inline;
        body = body b
      }
  | Atom _ | String _ | List _ -> None

let check_no_duplicate_decls decls =
  let (_ : Misc.Stdlib.String.Set.t) =
    List.fold_left
      (fun seen (decl : decl) ->
        if Misc.Stdlib.String.Set.mem decl.name seen
        then fail "the declaration %s is given twice" decl.name
        else Misc.Stdlib.String.Set.add decl.name seen)
      Misc.Stdlib.String.Set.empty decls
  in
  ()

let read_items ~file ~module_name ~line_of items =
  let item (decls, inductives, initialisers, missing) (offset, sexp) =
    try
      match decl sexp, sexp with
      | Some decl, _ -> decl :: decls, inductives, initialisers, missing
      | None, List (Atom "inductive" :: name :: ctors) ->
        let inductive =
          { type_name = string name; ctors = List.map ctor ctors }
        in
        decls, inductive :: inductives, initialisers, missing
      | None, List (Atom "init-order" :: names) ->
        ( decls,
          inductives,
          List.rev_append (List.map string names) initialisers,
          missing )
      | None, List [Atom "missing"; name] ->
        decls, inductives, initialisers, string name :: missing
      | None, (Atom _ | String _ | List _) -> fail "bad item %a" print_sexp sexp
    with Error msg -> error "%s, in the item at line %d" msg (line_of offset)
  in
  let decls, inductives, initialisers, missing =
    List.fold_left item ([], [], [], []) items
  in
  let decls = List.rev decls in
  check_no_duplicate_decls decls;
  { file;
    module_name;
    decls;
    inductives = List.rev inductives;
    init_order = List.rev initialisers;
    missing = List.rev missing
  }

let format_version = "8"

let read_file file =
  report_errors ~file (fun () ->
      let contents = In_channel.with_open_bin file In_channel.input_all in
      match parse_sexps contents with
      | (_, List [Atom "lcnf"; Atom version; module_name]) :: items ->
        if not (String.equal version format_version)
        then error "LCNF format version %s, expected %s" version format_version;
        read_items ~file ~module_name:(string module_name)
          ~line_of:(line_of_offset contents) items
      | (_, (Atom _ | String _ | List _)) :: _ | [] ->
        fail "missing (lcnf %s ...) header" format_version)
