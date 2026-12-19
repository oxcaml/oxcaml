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

module Name : sig
  type t

  include Identifiable.S with type t := t

  val of_string : string -> t

  val encoded : t -> string

  val display : t -> string
end = struct
  module Thing = struct
    type t = string

    let compare = String.compare

    let equal = String.equal

    let hash = String.hash

    let display name =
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

    let print ppf name = Format.pp_print_string ppf (display name)

    let output chan name = output_string chan (display name)
  end

  type t = Thing.t

  include Identifiable.Make (Thing)

  let of_string name = name

  let encoded name = name

  let display = Thing.display
end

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

module Var : sig
  type t

  include Identifiable.S with type t := t

  val of_int : int -> t

  val to_int : t -> int
end = struct
  type t = int

  include Identifiable.Make (Numbers.Int)

  let of_int var = var

  let to_int var = var
end

type arg =
  | Var of Var.t
  | Erased_arg

type binder =
  { var : Var.t;
    hint : string;
    ty : ty
  }

type ctor =
  { ctor_name : Name.t;
    cidx : int;
    number : int;
    size : int;
    usize : int;
    ssize : int;
    scalars : (int * ty) list
  }

type inductive =
  { type_name : Name.t;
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
  | Ap of Var.t * arg list
  | Mk of ctor * arg list
  | Plain_object of int * arg list
  | Oproj of int * Var.t
  | Uproj of int * Var.t
  | Sproj of int * int * Var.t
  | Fap of Name.t * arg list
  | Pap of Name.t * arg list
  | Box of ty * Var.t
  | Unbox of Var.t
  | Ctor_index of inductive * Var.t

type code =
  | Let of binder * value * code
  | Jp of Var.t * binder list * code * code
  | Jmp of Var.t * arg list
  | Cases of Var.t * inductive option * alt list
  | Ret of Var.t
  | Unreach
  | Uset of Var.t * int * Var.t * code
  | Sset of Var.t * int * Var.t * code

and alt =
  | Alt of ctor * code
  | Default of code

type body =
  | Code of code
  | Once of code
  | Extern of string
  | Init of Name.t
  | Import of string
  | Extern_unsupported of string

type inline_attribute =
  | Default_inline
  | Inline
  | Noinline
  | Macro_inline
  | Inline_if_reduce
  | Always_inline

type decl =
  { name : Name.t;
    is_root : bool;
    params : binder list;
    result : ty;
    loc : Location.t option;
    inline : inline_attribute;
    boxed_version : Name.t option;
    body : body
  }

type t =
  { file : string;
    module_name : string;
    decls : decl list;
    inductives : inductive list;
    init_order : Name.t list;
    missing : Name.t list
  }

let equal_ty ty1 ty2 =
  match ty1, ty2 with
  | Object, Object
  | Tobject, Tobject
  | Tagged, Tagged
  | Erased, Erased
  | Void, Void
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

let ty_is_scalar = function
  | Object | Tobject | Tagged | Erased | Void -> false
  | Uint8 | Uint16 | Uint32 | Uint64 | Usize | Float | Float32 -> true

let ty_is_void ty =
  match ty with
  | Void -> true
  | Object | Tobject | Tagged | Erased | Uint8 | Uint16 | Uint32 | Uint64
  | Usize | Float | Float32 ->
    false

let ctor_has_fields ctor = ctor.size > 0 || ctor.usize > 0 || ctor.ssize > 0

let ctor_has_scalars ctor = ctor.usize > 0 || ctor.ssize > 0

let ctor_scalar_base ctor = ctor.size + ctor.usize

type error =
  | Cannot_read of string
  | Unterminated_string
  | Invalid_hex_escape
  | Unknown_escape
  | Unclosed_list
  | Unmatched_parenthesis
  | Expected of
      { expected : string;
        found : string
      }
  | Out_of_range of
      { what : string;
        max : int;
        found : int
      }
  | Unknown_type_name of string
  | Scalar_field_of_wrong_type of
      { offset : int;
        ty : ty
      }
  | Scalar_field_out_of_place of
      { offset : int;
        ty : ty;
        ssize : int
      }
  | Constructor_out_of_order of
      { ctor : Name.t;
        cidx : int;
        position : int
      }
  | Too_many_constructors_with_fields of
      { type_name : Name.t;
        count : int
      }
  | Too_many_fields_before_scalars of
      { ctor : Name.t;
        type_name : Name.t;
        size : int
      }
  | Variable_bound_twice of Var.t
  | Unknown_constructor of Name.t
  | Unknown_type of Name.t
  | Unknown_declaration of Name.t
  | Closure_applied_to_no_arguments of Var.t
  | Wrong_number_of_fields of
      { ctor : ctor;
        found : int
      }
  | Ctoridx_call_mismatch of
      { var : Var.t;
        found : string
      }
  | Wrong_number_of_arguments of
      { callee : Name.t;
        params : int;
        found : int
      }
  | Partial_application_to_all_arguments of
      { callee : Name.t;
        args : int;
        params : int
      }
  | Partial_application_of_unboxed of Name.t
  | Uset_of_unallocated of Var.t
  | Uset_out_of_range of
      { index : int;
        ctor : ctor
      }
  | Field_set_twice of
      { index : int;
        var : Var.t
      }
  | Sset_of_unallocated of Var.t
  | Sset_with_wrong_base of
      { ctor : ctor;
        base : int
      }
  | Sset_of_missing_scalar of
      { ctor : ctor;
        ty : ty;
        offset : int
      }
  | Scalar_set_twice of
      { offset : int;
        var : Var.t
      }
  | Literal_of_wrong_type of
      { literal : ty;
        var : Var.t;
        ty : ty
      }
  | Duplicate_alternative of Name.t
  | Alternative_of_other_type of
      { ctor : Name.t;
        ctor_type : Name.t;
        type_name : Name.t
      }
  | Duplicate_default
  | Unexpected_parameters of
      { what : string;
        count : int
      }
  | Wrong_initialiser_arity of
      { initialiser : Name.t;
        params : int
      }
  | Given_twice of
      { what : string;
        name : Name.t;
        first_line : int
      }
  | Duplicate_init_order
  | Declared_and_missing of Name.t
  | Init_order_of_undeclared of Name.t
  | Wrong_version of string
  | Not_an_lcnf_file of string option
  | In_declaration of Name.t * error

exception Error of Location.t * error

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

(** An error in the file being read, in the text between the two offsets.
    {!read_file} raises {!Error} in its place, with the location of that text.
*)
exception Error_at of int * int * error

let fail_between start stop error = raise (Error_at (start, stop, error))

let fail_at sexp error = fail_between sexp.start sexp.stop error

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
      then fail_between start len Unterminated_string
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
              fail_between i (min len (i + 4)) Invalid_hex_escape)
          | Some _ | None -> fail_between i (min len (i + 2)) Unknown_escape)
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
      | (opening, _) :: _ -> fail_between opening (opening + 1) Unclosed_list
    else
      match s.[i], enclosing with
      | '(', _ -> go (i + 1) ~enclosing:((i, items) :: enclosing) ~items:[]
      | ')', [] -> fail_between i (i + 1) Unmatched_parenthesis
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

(** The number of elements of a list that an outline shows. *)
let outline_length = 8

(** The depth of nested lists that an outline shows. *)
let outline_depth = 2

(** Prints the outline of an s-expression. *)
let rec print_sexp_to_depth depth ppf sexp =
  match sexp.form with
  | Atom s -> Format.pp_print_string ppf s
  | String s -> Format.fprintf ppf "%S" s
  | List [] -> Format.pp_print_string ppf "()"
  | List (_ :: _) when depth <= 0 -> Format.pp_print_string ppf "(...)"
  | List (_ :: _ as l) ->
    let shown = List.filteri (fun i _ -> i < outline_length) l in
    Format.fprintf ppf "(%a%s)"
      (Format.pp_print_list
         ~pp_sep:(fun ppf () -> Format.pp_print_char ppf ' ')
         (print_sexp_to_depth (depth - 1)))
      shown
      (if List.compare_length_with l outline_length > 0 then " ..." else "")

let print_sexp = print_sexp_to_depth outline_depth

let expected sexp what =
  fail_at sexp
    (Expected { expected = what; found = Format.asprintf "%a" print_sexp sexp })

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
  if n > max then fail_at sexp (Out_of_range { what; max; found = n }) else n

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

let lean_name ~what sexp = Name.of_string (string ~what sexp)

let all_tys =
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
  match List.find_opt (fun ty -> String.equal (ty_name ty) name) all_tys with
  | Some ty -> ty
  | None -> fail_at sexp (Unknown_type_name name)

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

(* The table of inductive types *)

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
         | None -> fail_at sexp (Scalar_field_of_wrong_type { offset; ty })
         | Some width ->
           if offset < next || offset + width > ssize
           then fail_at sexp (Scalar_field_out_of_place { offset; ty; ssize })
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
      { ctor_name = lean_name ~what:"constructor name" name;
        cidx = int ~what:"constructor index" cidx;
        number = 0;
        size = int ~what:"number of object fields" size;
        usize = int ~what:"number of word-sized scalars" usize;
        ssize = int ~what:"number of bytes of scalars" ssize;
        scalars
      }
    in
    if ctor.cidx <> position
    then
      fail_at cidx
        (Constructor_out_of_order
           { ctor = ctor.ctor_name; cidx = ctor.cidx; position });
    { ctor with scalars = sorted_scalars sexp ~ssize:ctor.ssize scalars }
  | Atom _ | String _ | List _ ->
    expected sexp "(ctor \"name\" index size usize ssize (scalars ...))"

(** The greatest number of values that an OxCaml block can have before its
    scalars. The header of such a block stores that number plus one in eight
    bits. *)
let max_values_before_scalars = 254

let inductive sexp name ctors =
  let type_name = lean_name ~what:"type name" name in
  let ctors = List.mapi (fun position -> ctor ~position) ctors in
  (* The constructors with fields and those without are numbered separately. *)
  let (_ : int * int), ctors =
    List.fold_left_map
      (fun (immediates, blocks) (ctor : ctor) ->
        if ctor_has_fields ctor
        then (immediates, blocks + 1), { ctor with number = blocks }
        else (immediates + 1, blocks), { ctor with number = immediates })
      (0, 0) ctors
  in
  let blocks = List.length (List.filter ctor_has_fields ctors) in
  if blocks > Config.max_tag + 1
  then
    fail_at sexp
      (Too_many_constructors_with_fields { type_name; count = blocks });
  List.iter
    (fun (ctor : ctor) ->
      if ctor_has_scalars ctor && ctor.size > max_values_before_scalars
      then
        fail_at sexp
          (Too_many_fields_before_scalars
             { ctor = ctor.ctor_name; type_name; size = ctor.size }))
    ctors;
  { type_name; ctors }

(* Declarations *)

(** The tables of the entities that the code of a declaration may refer to. *)
type tables =
  { signatures : binder list Name.Map.t;
        (** The parameters of the declarations of the file. *)
    boxed_only : Name.Set.t;
        (** The declarations that take and return only boxed values. *)
    missing_names : Name.Set.t;
    ctors : ctor Name.Map.t;
    ctor_types : Name.t Name.Map.t;  (** The type of each constructor. *)
    inductives : inductive Name.Map.t
  }

(** A field of a variable, by index or byte offset. *)
module Field = Identifiable.Make (Identifiable.Pair (Var.T) (Numbers.Int))

(** The state used while reading the code of a declaration. *)
type decl_state =
  { tables : tables;
    bound : unit Var.Tbl.t;  (** The variables and join points bound so far. *)
    allocated : ctor Var.Tbl.t;
        (** The variables bound to a new constructor object. *)
    usets : unit Field.Tbl.t;
    ssets : unit Field.Tbl.t
        (** The scalar fields set so far, by variable and field or byte offset.
        *)
  }

let var sexp = Var.of_int (int ~what:"variable" sexp)

let bind st sexp var =
  if Var.Tbl.mem st.bound var
  then fail_at sexp (Variable_bound_twice var)
  else Var.Tbl.add st.bound var ()

let binder ~var:var_sexp ~hint ~ty:t =
  { var = var var_sexp; hint = string ~what:"name hint" hint; ty = ty t }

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
  match Name.Map.find_opt name st.tables.ctors with
  | Some ctor -> ctor
  | None -> fail_at sexp (Unknown_constructor name)

let find_inductive st sexp name =
  match Name.Map.find_opt name st.tables.inductives with
  | Some inductive -> inductive
  | None -> fail_at sexp (Unknown_type name)

(** The parameters of a declaration that the code applies, or [None] if Lean
    provided no code for it. *)
let callee st sexp name =
  match Name.Map.find_opt name st.tables.signatures with
  | Some params -> Some params
  | None ->
    if Name.Set.mem name st.tables.missing_names
    then None
    else fail_at sexp (Unknown_declaration name)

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
    | "ap", [f] -> fail_at sexp (Closure_applied_to_no_arguments (var f))
    | "ap", f :: args -> Ap (var f, List.map arg args)
    | "mk", c :: args ->
      let name = lean_name ~what:"constructor" c in
      let args = List.map arg args in
      let ctor = find_ctor st c name in
      if List.compare_length_with args ctor.size <> 0
      then
        fail_at sexp (Wrong_number_of_fields { ctor; found = List.length args });
      Mk (ctor, args)
    | "object", tag :: args ->
      Plain_object
        (int_in ~what:"tag" ~max:Config.max_tag tag, List.map arg args)
    | "oproj", [i; x] -> Oproj (int ~what:"field index" i, var x)
    | "uproj", [i; x] -> Uproj (int ~what:"field index" i, var x)
    | "sproj", [base; offset; x] ->
      Sproj (int ~what:"base" base, int ~what:"byte offset" offset, var x)
    | "ctoridx", [type_sexp; x; call] -> (
      let type_name = lean_name ~what:"type name" type_sexp in
      let inductive = find_inductive st type_sexp type_name in
      let x' = var x in
      match value st call with
      | Fap (_, args)
        when match List.rev args with
             | Var last :: _ -> Var.equal last x'
             | Erased_arg :: _ | [] -> false ->
        Ctor_index (inductive, x')
      | Fap _ | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _
      | Uproj _ | Sproj _ | Pap _ | Box _ | Unbox _ | Ctor_index _ ->
        fail_at call
          (Ctoridx_call_mismatch
             { var = x'; found = Format.asprintf "%a" print_sexp call }))
    | "fap", f :: args -> (
      let name = lean_name ~what:"declaration" f in
      let args = List.map arg args in
      match callee st f name with
      | Some params when List.compare_lengths params args <> 0 ->
        fail_at sexp
          (Wrong_number_of_arguments
             { callee = name;
               params = List.length params;
               found = List.length args
             })
      | Some _ | None -> Fap (name, args))
    | "pap", f :: args -> (
      let name = lean_name ~what:"declaration" f in
      let args = List.map arg args in
      match callee st f name with
      | Some params when List.compare_lengths args params >= 0 ->
        fail_at sexp
          (Partial_application_to_all_arguments
             { callee = name;
               args = List.length args;
               params = List.length params
             })
      | Some _ when not (Name.Set.mem name st.tables.boxed_only) ->
        fail_at sexp (Partial_application_of_unboxed name)
      | Some _ | None -> Pap (name, args))
    | "box", [t; x] -> Box (ty t, var x)
    | "unbox", [x] -> Unbox (var x)
    | _, _ -> (
      match value_grammar op with
      | Some grammar -> expected sexp grammar
      | None -> expected sexp "a value"))
  | Atom _ | String _ | List _ -> expected sexp "a value"

let check_uset st sexp x index =
  match Var.Tbl.find_opt st.allocated x with
  | None -> fail_at sexp (Uset_of_unallocated x)
  | Some ctor ->
    if index < ctor.size || index >= ctor_scalar_base ctor
    then fail_at sexp (Uset_out_of_range { index; ctor });
    if Field.Tbl.mem st.usets (x, index)
    then fail_at sexp (Field_set_twice { index; var = x });
    Field.Tbl.add st.usets (x, index) ()

let check_sset st sexp x ~base ~offset ~ty:t =
  match Var.Tbl.find_opt st.allocated x with
  | None -> fail_at sexp (Sset_of_unallocated x)
  | Some ctor ->
    if base <> ctor_scalar_base ctor
    then fail_at sexp (Sset_with_wrong_base { ctor; base });
    if
      not
        (List.exists
           (fun (offset', t') -> Int.equal offset offset' && equal_ty t t')
           ctor.scalars)
    then fail_at sexp (Sset_of_missing_scalar { ctor; ty = t; offset });
    if Field.Tbl.mem st.ssets (x, offset)
    then fail_at sexp (Scalar_set_twice { offset; var = x });
    Field.Tbl.add st.ssets (x, offset) ()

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
        fail_at v
          (Literal_of_wrong_type
             { literal = lit_ty lit; var = binder.var; ty = binder.ty })
      | Lit _ | Erased_value | Ap _ | Mk _ | Plain_object _ | Oproj _ | Uproj _
      | Sproj _ | Fap _ | Pap _ | Box _ | Unbox _ | Ctor_index _ ->
        ());
      (match value with
      | Mk (ctor, _) -> Var.Tbl.replace st.allocated binder.var ctor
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
      :: ({ form = String _; _ } as type_sexp)
      :: alts) ->
    let type_name = lean_name ~what:"type name" type_sexp in
    let inductive = find_inductive st type_sexp type_name in
    Cases (var x, Some inductive, alternatives st (Some type_name) alts)
  | List ({ form = Atom "cases"; _ } :: x :: alts) ->
    Cases (var x, None, alternatives st None alts)
  | List [{ form = Atom "ret"; _ }; x] -> Ret (var x)
  | List [{ form = Atom "unreach"; _ }] -> Unreach
  | List ({ form = Atom op; _ } :: _) when Option.is_some (code_grammar op) ->
    expected sexp (Option.get (code_grammar op))
  | Atom _ | String _ | List _ -> expected sexp "code"

and alternatives st type_name alts =
  let alts, (_ : Name.Set.t), (_ : bool) =
    List.fold_left
      (fun (alts, seen, has_default) alt ->
        match alt.form with
        | List [{ form = Atom "alt"; _ }; c; k] ->
          let name = lean_name ~what:"constructor" c in
          if Name.Set.mem name seen
          then fail_at alt (Duplicate_alternative name);
          let ctor = find_ctor st c name in
          (match Name.Map.find_opt name st.tables.ctor_types, type_name with
          | Some ctor_type, Some type_name
            when not (Name.equal ctor_type type_name) ->
            fail_at alt
              (Alternative_of_other_type { ctor = name; ctor_type; type_name })
          | (Some _ | None), _ -> ());
          Alt (ctor, code st k) :: alts, Name.Set.add name seen, has_default
        | List [{ form = Atom "default"; _ }; k] ->
          if has_default then fail_at alt Duplicate_default;
          Default (code st k) :: alts, seen, true
        | Atom _ | String _ | List _ ->
          expected alt "(alt \"constructor\" code) or (default code)")
      ([], Name.Set.empty, false)
      alts
  in
  List.rev alts

let location sexp =
  match sexp.form with
  | List [{ form = Atom "noloc"; _ }] -> None
  | List [{ form = Atom "loc"; _ }; file; line; column; end_line; end_column] ->
    let file = string ~what:"file name" file in
    let position line column : Lexing.position =
      { pos_fname = file;
        pos_lnum = int ~what:"line" line;
        pos_bol = 0;
        pos_cnum = int ~what:"column" column
      }
    in
    let loc_start = position line column in
    let loc_end = position end_line end_column in
    Some { Location.loc_start; loc_end; loc_ghost = false }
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
  with Error_at (start, stop, error) ->
    raise (Error_at (start, stop, In_declaration (name, error)))

(** A declaration whose body has not been read yet. *)
type decl_header =
  { header : decl;
    body_sexp : sexp;
    decl_sexp : sexp
  }

let decl_header sexp name root params result loc inline body =
  let name = lean_name ~what:"declaration name" name in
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
        boxed_version = None;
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
      fail_at sexp
        (Unexpected_parameters { what; count = List.length decl.params })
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
    let name = lean_name ~what:"declaration" f in
    (match callee st f name with
    | Some params when List.compare_length_with params 1 <> 0 ->
      fail_at f
        (Wrong_initialiser_arity
           { initialiser = name; params = List.length params })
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
  match Name.Map.find_opt name seen with
  | Some (earlier : sexp) ->
    fail_at sexp
      (Given_twice { what; name; first_line = line_of earlier.start })
  | None -> Name.Map.add name sexp seen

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
          | Some _ -> fail_at sexp Duplicate_init_order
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
      Name.Map.empty headers
  in
  let missing =
    List.map
      (fun sexp ->
        let name = lean_name ~what:"declaration name" sexp in
        if Name.Map.mem name declared
        then fail_at sexp (Declared_and_missing name);
        sexp, name)
      (List.rev missing)
  in
  let (_ : sexp Name.Map.t) =
    List.fold_left
      (fun seen (sexp, name) ->
        add_new ~line_of ~what:"Missing declaration" sexp name seen)
      Name.Map.empty missing
  in
  let (_ : sexp Name.Map.t), (_ : sexp Name.Map.t) =
    List.fold_left
      (fun (types, ctors) (sexp, (inductive : inductive)) ->
        ( add_new ~line_of ~what:"Type" sexp inductive.type_name types,
          List.fold_left
            (fun ctors (ctor : ctor) ->
              add_new ~line_of ~what:"Constructor" sexp ctor.ctor_name ctors)
            ctors inductive.ctors ))
      (Name.Map.empty, Name.Map.empty)
      inductives
  in
  let inductives = List.map snd inductives in
  let tables =
    { signatures =
        List.fold_left
          (fun map { header; _ } -> Name.Map.add header.name header.params map)
          Name.Map.empty headers;
      boxed_only =
        List.fold_left
          (fun set { header; _ } ->
            if is_boxed_only header then Name.Set.add header.name set else set)
          Name.Set.empty headers;
      missing_names = Name.Set.of_list (List.map snd missing);
      ctors =
        List.fold_left
          (fun map (inductive : inductive) ->
            List.fold_left
              (fun map (ctor : ctor) -> Name.Map.add ctor.ctor_name ctor map)
              map inductive.ctors)
          Name.Map.empty inductives;
      ctor_types =
        List.fold_left
          (fun map (inductive : inductive) ->
            List.fold_left
              (fun map (ctor : ctor) ->
                Name.Map.add ctor.ctor_name inductive.type_name map)
              map inductive.ctors)
          Name.Map.empty inductives;
      inductives =
        List.fold_left
          (fun map (inductive : inductive) ->
            Name.Map.add inductive.type_name inductive map)
          Name.Map.empty inductives
    }
  in
  let boxed_version name =
    let boxed = Name.of_string (Name.encoded name ^ "._boxed") in
    if Name.Map.mem boxed declared then Some boxed else None
  in
  let decls =
    List.map
      (fun { header; body_sexp; decl_sexp } ->
        let st =
          { tables;
            bound = Var.Tbl.create 16;
            allocated = Var.Tbl.create 16;
            usets = Field.Tbl.create 16;
            ssets = Field.Tbl.create 16
          }
        in
        in_declaration_at header.name (fun () ->
            List.iter
              (fun (param : binder) -> bind st decl_sexp param.var)
              header.params;
            { header with
              boxed_version = boxed_version header.name;
              body = body st header body_sexp
            }))
      headers
  in
  let init_order =
    match init_order with
    | None -> []
    | Some names ->
      let (_ : sexp Name.Map.t) =
        List.fold_left
          (fun seen sexp ->
            let name = lean_name ~what:"declaration name" sexp in
            if not (Name.Map.mem name declared)
            then fail_at sexp (Init_order_of_undeclared name);
            add_new ~line_of ~what:"Initialised declaration" sexp name seen)
          Name.Map.empty names
      in
      List.map (lean_name ~what:"declaration name") names
  in
  { file;
    module_name;
    decls;
    inductives;
    init_order;
    missing = List.map snd missing
  }

let format_version = "8"

(** The first form of a file. *)
let header = Printf.sprintf "(lcnf %s \"module\")" format_version

let reexport = "re-export it with the exporter of this compiler"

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
    try In_channel.with_open_bin file In_channel.input_all
    with Sys_error msg ->
      raise (Error (Location.in_file file, Cannot_read msg))
  in
  let line_of offset =
    (location_in ~file contents ~start:offset ~stop:offset).loc_start.pos_lnum
  in
  try
    match parse_sexps contents with
    | [] -> fail_between 0 0 (Not_an_lcnf_file None)
    | first :: items -> (
      match first.form with
      | List
          [ { form = Atom "lcnf"; _ };
            ({ form = Atom version; _ } as version_sexp);
            module_name ] ->
        if not (String.equal version format_version)
        then fail_at version_sexp (Wrong_version version);
        read_items ~file
          ~module_name:(string ~what:"module name" module_name)
          ~line_of items
      | Atom _ | String _ | List _ ->
        fail_at first
          (Not_an_lcnf_file (Some (Format.asprintf "%a" print_sexp first))))
  with Error_at (start, stop, error) ->
    raise (Error (location_in ~file contents ~start ~stop, error))

(* Reporting of errors *)

let plural n word = Printf.sprintf "%d %s%s" n word (if n = 1 then "" else "s")

let rec report_error ppf error =
  let open Format_doc in
  let name = Name.display in
  let number = Var.to_int in
  match error with
  | Cannot_read msg -> fprintf ppf "%s" msg
  | Unterminated_string ->
    fprintf ppf
      "Unterminated string; expected a closing quote before the end of the file"
  | Invalid_hex_escape ->
    fprintf ppf "Expected two hexadecimal digits after \\x"
  | Unknown_escape ->
    fprintf ppf
      "Unknown escape in a string; expected \\\", \\\\ or \\x followed by two \
       hexadecimal digits"
  | Unclosed_list ->
    fprintf ppf "Expected ')' for this list; reached the end of the file"
  | Unmatched_parenthesis -> fprintf ppf "Unmatched ')'"
  | Expected { expected; found } ->
    fprintf ppf "Expected %s, got %s" expected found
  | Out_of_range { what; max; found } ->
    fprintf ppf "Expected a decimal %s in [0, %d], got %d" what max found
  | Unknown_type_name type_name ->
    fprintf ppf "Unknown type %S; expected one of %s" type_name
      (String.concat ", " (List.map ty_name all_tys))
  | Scalar_field_of_wrong_type { offset; ty } ->
    fprintf ppf
      "Scalar field at byte %d has type %s; expected UInt8, UInt16, UInt32, \
       UInt64, Float or Float32"
      offset (ty_name ty)
  | Scalar_field_out_of_place { offset; ty; ssize } ->
    fprintf ppf
      "Scalar field at byte %d (%s) overlaps another or lies outside the %d \
       bytes of scalars"
      offset (ty_name ty) ssize
  | Constructor_out_of_order { ctor; cidx; position } ->
    fprintf ppf "Constructor %s has index %d; expected %d, its position"
      (name ctor) cidx position
  | Too_many_constructors_with_fields { type_name; count } ->
    fprintf ppf
      "Type %s has %d constructors with fields; at most %d are supported"
      (name type_name) count (Config.max_tag + 1)
  | Too_many_fields_before_scalars { ctor; type_name; size } ->
    fprintf ppf
      "Constructor %s of type %s has scalar fields and %d object fields; at \
       most %d object fields are supported in a constructor with scalar fields"
      (name ctor) (name type_name) size max_values_before_scalars
  | Variable_bound_twice var ->
    fprintf ppf "Variable %d is bound twice in this declaration" (number var)
  | Unknown_constructor ctor ->
    fprintf ppf "Unknown constructor %s: no type of the file has it" (name ctor)
  | Unknown_type type_name ->
    fprintf ppf "Unknown type %s: not in the file" (name type_name)
  | Unknown_declaration decl ->
    fprintf ppf "Unknown declaration %s: neither declared nor listed as missing"
      (name decl)
  | Closure_applied_to_no_arguments var ->
    fprintf ppf
      "Application of closure %d to no arguments; expected at least one"
      (number var)
  | Wrong_number_of_fields { ctor; found } ->
    fprintf ppf "Constructor %s has %s; got %d" (name ctor.ctor_name)
      (plural ctor.size "object field")
      found
  | Ctoridx_call_mismatch { var; found } ->
    fprintf ppf "Expected a call whose last argument is %d, got %s" (number var)
      found
  | Wrong_number_of_arguments { callee; params; found } ->
    fprintf ppf "Call to %s expects %s, got %d" (name callee)
      (plural params "argument") found
  | Partial_application_to_all_arguments { callee; args; params } ->
    fprintf ppf "Partial application of %s to %s; it has %s, so expected fewer"
      (name callee) (plural args "argument")
      (plural params "parameter")
  | Partial_application_of_unboxed callee ->
    fprintf ppf
      "Partial application of %s, which takes or returns unboxed values; \
       expected a function that takes and returns boxed values"
      (name callee)
  | Uset_of_unallocated var ->
    fprintf ppf "uset of variable %d, which is not bound to a new constructor"
      (number var)
  | Uset_out_of_range { index; ctor } ->
    fprintf ppf
      "uset of field %d of %s, whose word-sized scalars are fields %d to %d"
      index (name ctor.ctor_name) ctor.size
      (ctor_scalar_base ctor - 1)
  | Field_set_twice { index; var } ->
    fprintf ppf "Field %d of variable %d is set twice" index (number var)
  | Sset_of_unallocated var ->
    fprintf ppf "sset of variable %d, which is not bound to a new constructor"
      (number var)
  | Sset_with_wrong_base { ctor; base } ->
    fprintf ppf "sset of %s with base %d; expected %d" (name ctor.ctor_name)
      base (ctor_scalar_base ctor)
  | Sset_of_missing_scalar { ctor; ty; offset } ->
    fprintf ppf "%s has no scalar of type %s at byte %d" (name ctor.ctor_name)
      (ty_name ty) offset
  | Scalar_set_twice { offset; var } ->
    fprintf ppf "The scalar at byte %d of variable %d is set twice" offset
      (number var)
  | Literal_of_wrong_type { literal; var; ty } ->
    fprintf ppf "Literal of type %s bound to variable %d of type %s"
      (ty_name literal) (number var) (ty_name ty)
  | Duplicate_alternative ctor ->
    fprintf ppf "Second alternative for %s in this match" (name ctor)
  | Alternative_of_other_type { ctor; ctor_type; type_name } ->
    fprintf ppf "Alternative %s is a constructor of %s, not of %s" (name ctor)
      (name ctor_type) (name type_name)
  | Duplicate_default -> fprintf ppf "Second default in this match"
  | Unexpected_parameters { what; count } ->
    fprintf ppf "%s must have no parameters, got %d" what count
  | Wrong_initialiser_arity { initialiser; params } ->
    fprintf ppf
      "The initialiser %s must take one parameter (the IO world); it has %d"
      (name initialiser) params
  | Given_twice { what; name = given; first_line } ->
    fprintf ppf "%s %s is given twice; first at line %d" what (name given)
      first_line
  | Duplicate_init_order ->
    fprintf ppf "Second init-order; expected one at most"
  | Declared_and_missing decl ->
    fprintf ppf "Declaration %s is both declared and missing" (name decl)
  | Init_order_of_undeclared decl ->
    fprintf ppf "init-order names %s, which is not declared" (name decl)
  | Wrong_version version ->
    fprintf ppf
      "This file is in version %s of the LCNF format, but this compiler reads \
       version %s: %s"
      version format_version reexport
  | Not_an_lcnf_file (Some found) ->
    fprintf ppf "Expected %s, got %s: %s" header found reexport
  | Not_an_lcnf_file None -> fprintf ppf "Expected %s, got an empty file" header
  | In_declaration (decl, error) ->
    fprintf ppf "In declaration %s: %a" (name decl) report_error error

let () =
  Location.register_error_of_exn (function
    | Error (loc, error) ->
      Some (Location.error_of_printer ~loc report_error error)
    | _ -> None)
