(* The generator's internal representation of a subset of OxCaml. *)
open Asttypes
open Parsetree_helpers

(** Names of generated value bindings, including variables and functions. *)
module Name = struct
  type t = string

  (** Check the string is a valid lowercase value identifier. *)
  let of_string string =
    let invalid () =
      Misc.fatal_errorf "Name.of_string: invalid name %S" string
    in
    match Misc.Utf8_lexeme.normalize string with
    | Error _ -> invalid ()
    | Ok name ->
      if
        String.equal name "" || String.equal name "_"
        || Misc.Utf8_lexeme.is_capitalized name
        || not (Misc.Utf8_lexeme.is_valid_identifier name)
      then invalid ()
      else name

  let to_string s = s

  let equal = String.equal
end

module NumberTy = struct
  module Base = struct
    type t =
      | Float
      | Float32
      | Int
      | Nativeint
      | Int64
      | Int32
      | Int16
      | Int8

    let all = [Float; Float32; Int; Nativeint; Int64; Int32; Int16; Int8]

    let equal left right =
      match left, right with
      | Float, Float
      | Float32, Float32
      | Int, Int
      | Nativeint, Nativeint
      | Int64, Int64
      | Int32, Int32
      | Int16, Int16
      | Int8, Int8 ->
        true
      | (Float | Float32 | Int | Nativeint | Int64 | Int32 | Int16 | Int8), _ ->
        false

    let to_module = function
      | Float -> "Float"
      | Float32 -> "Float32"
      | Int -> "Int"
      | Nativeint -> "Nativeint"
      | Int64 -> "Int64"
      | Int32 -> "Int32"
      | Int16 -> "Int16"
      | Int8 -> "Int8"

    let is_floating_point = function
      | Float | Float32 -> true
      | Int | Nativeint | Int64 | Int32 | Int16 | Int8 -> false
  end

  type t =
    { base : Base.t;
      unboxed : bool
    }

  let boxed base = { base; unboxed = false }

  let unboxed base = { base; unboxed = true }

  let equal left right =
    Base.equal left.base right.base && Bool.equal left.unboxed right.unboxed

  let to_module t = Base.to_module t.base ^ if t.unboxed then "_u" else ""

  let to_string ?(no_hash = false) t =
    String.lowercase_ascii (Base.to_module t.base)
    ^ if t.unboxed then if no_hash then "_u" else "#" else ""

  let to_code t =
    let no_hash =
      match t.base with
      | Float32 | Nativeint | Int64 | Int32 -> true
      | Float | Int | Int16 | Int8 -> false
    in
    Ast_helper.Typ.constr (lid (to_string ~no_hash t)) []

  let converter_name ~from ~to_ =
    Format.sprintf "%s_of_%s"
      (to_string ~no_hash:true to_)
      (to_string ~no_hash:true from)

  let is_floating_point t = Base.is_floating_point t.base

  let all = List.concat_map (fun base -> [boxed base; unboxed base]) Base.all
end

module Number = struct
  type t =
    | Float of int64
    | Float32 of int32
    | Int of int
    | Nativeint of Nativeint.t
    | Int64 of int64
    | Int32 of int32
    | Int16 of int
    | Int8 of int

  (* CR-someday xclerc: This feels like a hacky workaround, maybe change the
     generation to be more direct for each numeric type. *)

  (* This function truncates an int64 to an int of a given [width], meaning that
     its last [width] bits are kept, the rest is zeroed and the sign is
     preserved. *)
  let truncate_signed ~width x =
    let shift = 64 - width in
    Int64.(to_int (shift_right (shift_left x shift) shift))

  let of_integral_bits (base : NumberTy.Base.t) bits =
    match base with
    | Int -> Int (Int64.to_int bits)
    | Nativeint -> Nativeint (Int64.to_nativeint bits)
    | Int64 -> Int64 bits
    | Int32 -> Int32 (Int64.to_int32 bits)
    | Int16 -> Int16 (truncate_signed ~width:16 bits)
    | Int8 -> Int8 (truncate_signed ~width:8 bits)
    | Float | Float32 ->
      Misc.fatal_errorf "Number.of_integral_bits: expected an integral type"

  let to_pattern number =
    let integer value suffix =
      Ast_helper.Pat.constant
        (Ast_helper.Const.mk (Pconst_integer (value, suffix)))
    in
    match number with
    | Int n -> integer (Int.to_string n) None
    | Nativeint n -> integer (Nativeint.to_string n) (Some 'n')
    | Int64 n -> integer (Int64.to_string n) (Some 'L')
    | Int32 n -> integer (Int32.to_string n) (Some 'l')
    | Float _ | Float32 _ | Int16 _ | Int8 _ ->
      Misc.fatal_errorf "Number.to_pattern: unsupported type"

  let to_code ~unboxed number =
    let constant desc = Ast_helper.Exp.constant (Ast_helper.Const.mk desc) in
    let integer value suffix =
      constant
        (if unboxed
         then Pconst_unboxed_integer (value, suffix)
         else Pconst_integer (value, if suffix = 'm' then None else Some suffix))
    in
    let floating_point ~value ~suffix ~unbox boxed =
      if not unboxed
      then boxed
      else if Float.is_finite value
      then
        (* Hexadecimal literals preserve every finite value, including signed
           zero and subnormals. NaNs and infinities have no literal spelling. *)
        constant (Pconst_unboxed_float (Printf.sprintf "%h" value, suffix))
      else apply unbox [boxed]
    in
    match number with
    | Float bits ->
      floating_point ~value:(Int64.float_of_bits bits) ~suffix:None
        ~unbox:(qualified_ident "Float_u" "of_float")
        (apply
           (qualified_ident "Int64" "float_of_bits")
           [Ast_helper.Exp.constant (Ast_helper.Const.int64 bits)])
    | Float32 bits ->
      floating_point ~value:(Int32.float_of_bits bits) ~suffix:(Some 's')
        ~unbox:(qualified_ident "Float32_u" "of_float32")
        (apply
           (qualified_ident "Float32" "of_bits")
           [Ast_helper.Exp.constant (Ast_helper.Const.int32 bits)])
    | Int n -> integer (Int.to_string n) 'm'
    | Nativeint n -> integer (Nativeint.to_string n) 'n'
    | Int64 n -> integer (Int64.to_string n) 'L'
    | Int32 n -> integer (Int32.to_string n) 'l'
    | Int16 n -> integer (Int.to_string n) 'S'
    | Int8 n -> integer (Int.to_string n) 's'
end

module Ty = struct
  type t =
    | Number of NumberTy.t
    | Array of t * int list
    | Unboxed_tuple of t list
    | Record of record
    | Variant of variant
    | Or_null of t
    | Bool
    | String
    | Arrow of t * t
    | Unit_u

  and record =
    { id : int; (* Unique record ID. *)
      fields : field list;
      unboxed : bool
    }

  and field =
    { index : int;
      ty : t;
      is_mutable : bool
    }

  and variant =
    { variant_id : int;
      constructors : constructor list
    }

  and constructor =
    { constructor_index : int;
      args : t list
    }

  let rec equal left right =
    match left, right with
    | Number l, Number r -> NumberTy.equal l r
    | Array (l, ls), Array (r, rs) -> equal l r && List.equal Int.equal ls rs
    | Unboxed_tuple l, Unboxed_tuple r -> List.equal equal l r
    | Record l, Record r -> l.id = r.id && Bool.equal l.unboxed r.unboxed
    | Variant l, Variant r -> Int.equal l.variant_id r.variant_id
    | Or_null l, Or_null r -> equal l r
    | Bool, Bool | String, String | Unit_u, Unit_u -> true
    | Arrow (l, l_result), Arrow (r, r_result) ->
      equal l r && equal l_result r_result
    | ( ( Number _ | Array _ | Unboxed_tuple _ | Record _ | Variant _
        | Or_null _ | Bool | String | Arrow _ | Unit_u ),
        _ ) ->
      false

  let curry params result =
    List.fold_right (fun param result -> Arrow (param, result)) params result

  let rec uncurry = function
    | Arrow (param, result) ->
      let params, result = uncurry result in
      param :: params, result
    | ( Number _ | Array _ | Unboxed_tuple _ | Record _ | Variant _ | Or_null _
      | Bool | String | Unit_u ) as ty ->
      [], ty

  let variant_name variant = Format.sprintf "variant_%d" variant.variant_id

  let constructor_name variant constructor =
    Format.sprintf "Variant_%d_C%d" variant.variant_id
      constructor.constructor_index

  let record_name { id; unboxed; _ } =
    Format.sprintf "record_%d_%s" id (if unboxed then "u" else "b")

  let field_name record { index; _ } =
    Format.sprintf "%s_field_%d" (record_name record) index

  let rec to_code = function
    | Number nty -> NumberTy.to_code nty
    | Array (element_ty, dimensions) ->
      List.fold_left
        (fun ty _ -> Ast_helper.Typ.constr (lid "array") [ty])
        (to_code element_ty) dimensions
    | Unboxed_tuple components ->
      Ast_helper.Typ.unboxed_tuple
        (List.map (fun ty -> None, to_code ty) components)
    | Record record -> Ast_helper.Typ.constr (lid (record_name record)) []
    | Variant variant -> Ast_helper.Typ.constr (lid (variant_name variant)) []
    | Or_null ty -> Ast_helper.Typ.constr (lid "or_null") [to_code ty]
    | Bool -> Ast_helper.Typ.constr (lid "bool") []
    | String -> Ast_helper.Typ.constr (lid "string") []
    | Arrow (param, result) ->
      Ast_helper.Typ.arrow Nolabel (to_code param) (to_code result) [] []
    | Unit_u -> Ast_helper.Typ.constr (lid "unit#") []
end

module Sum = struct
  type t =
    | Variant of Ty.variant
    | Or_null of Ty.t

  let ty = function
    | Variant variant -> Ty.Variant variant
    | Or_null payload -> Ty.Or_null payload

  let constructors = function
    | Variant variant -> variant.constructors
    | Or_null payload ->
      [ { Ty.constructor_index = 0; args = [] };
        { Ty.constructor_index = 1; args = [payload] } ]

  let constructor_name sum (constructor : Ty.constructor) =
    match sum with
    | Variant variant -> Ty.constructor_name variant constructor
    | Or_null _ -> (
      match constructor.constructor_index with
      | 0 -> "Null"
      | 1 -> "This"
      | _ -> Misc.fatal_errorf "Or_null: invalid constructor index")

  let constructor_pattern_of_patterns sum (constructor : Ty.constructor)
      patterns =
    if List.length patterns <> List.length constructor.args
    then Misc.fatal_errorf "Constructor pattern: incorrect number of arguments";
    let arg =
      match patterns with
      | [] -> None
      | [pattern] -> Some ([], pattern)
      | patterns ->
        Some
          ( [],
            Ast_helper.Pat.tuple (List.map (fun p -> None, p) patterns) Closed
          )
    in
    Ast_helper.Pat.construct (lid (constructor_name sum constructor)) arg

  let constructor_pattern sum constructor names =
    constructor_pattern_of_patterns sum constructor
      (List.map
         (fun name -> Ast_helper.Pat.var (loc (Name.to_string name)))
         names)
end

module Binding = struct
  type t =
    { name : Name.t;
      ty : Ty.t;
      is_mutable : bool
    }
end

module Exn = struct
  type t =
    | Division_by_zero
    | Generated of
        { id : int;
          payload : Ty.t option
        }

  let equal left right =
    match left, right with
    | Division_by_zero, Division_by_zero -> true
    | Generated left, Generated right -> Int.equal left.id right.id
    | Division_by_zero, Generated _ | Generated _, Division_by_zero -> false

  let name = function
    | Division_by_zero -> "Division_by_zero"
    | Generated { id; _ } -> Format.sprintf "Exn_%d" id

  let payload = function
    | Division_by_zero -> None
    | Generated { payload; _ } -> payload

  let to_code = function
    | Division_by_zero -> None
    | Generated { payload; _ } as t ->
      let args =
        match payload with
        | None -> []
        | Some ty -> [Ast_helper.Type.constructor_arg (Ty.to_code ty)]
      in
      Some
        (Ast_helper.Str.exception_
           (Ast_helper.Te.mk_exception
              (Ast_helper.Te.decl ~args:(Parsetree.Pcstr_tuple args)
                 (loc (name t)))))
end

module Eff = struct
  type t =
    { id : int;
      payload : Ty.t;
      result : Ty.t
    }

  let equal left right = Int.equal left.id right.id

  let constructor_name { id; _ } = Format.sprintf "Eff_%d" id

  let handler_name { id; _ } = Format.sprintf "handle_%d" id

  let effect_lid = ldot "Effect" "t"

  (* [Effect.Deep.name] *)
  let deep name = loc (Longident.Ldot (ldot "Effect" "Deep", loc name))

  (* [type _ Effect.t += Eff_i : payload -> result Effect.t] *)
  let declaration ({ payload; result; _ } as t) =
    Ast_helper.Str.type_extension
      (Ast_helper.Te.mk
         ~params:[Ast_helper.Typ.any None, (NoVariance, NoInjectivity)]
         effect_lid
         [ Ast_helper.Te.decl
             ~args:
               (Parsetree.Pcstr_tuple
                  [Ast_helper.Type.constructor_arg (Ty.to_code payload)])
             ~res:(Ast_helper.Typ.constr effect_lid [Ty.to_code result])
             (loc (constructor_name t)) ])

  (* [let handle_i f (resume : payload -> result) = Effect.Deep.try_with f () {
     effc }], where [effc] resumes the continuation of [Eff_i v] with [resume
     v]. The annotation keeps [result] from escaping the scope of the locally
     abstract type of [effc]. *)
  let handler ({ payload; result; _ } as t) =
    let a = Ast_helper.Typ.constr (lid "a") [] in
    let continuation =
      Ast_helper.Typ.constr (deep "continuation") [a; Ast_helper.Typ.any None]
    in
    let resume =
      function_
        [ value_param
            (Ast_helper.Pat.constraint_
               (Ast_helper.Pat.var (loc "k"))
               (Some continuation) []) ]
        (apply
           (Ast_helper.Exp.ident (deep "continue"))
           [ident "k"; apply (ident "resume") [ident "v"]])
    in
    let effc =
      Ast_helper.Exp.function_
        [ { pparam_loc = Location.none;
            pparam_desc = Pparam_newtype (loc "a", None)
          };
          value_param
            (Ast_helper.Pat.constraint_
               (Ast_helper.Pat.var (loc "eff"))
               (Some (Ast_helper.Typ.constr effect_lid [a]))
               []) ]
        { mode_annotations = [];
          ret_mode_annotations = [];
          ret_type_constraint = None
        }
        (Pfunction_body
           (Ast_helper.Exp.match_ (ident "eff")
              [ Ast_helper.Exp.case
                  (Ast_helper.Pat.construct
                     (lid (constructor_name t))
                     (Some ([], Ast_helper.Pat.var (loc "v"))))
                  (Ast_helper.Exp.construct (lid "Some") (Some resume));
                Ast_helper.Exp.case (Ast_helper.Pat.any ())
                  (Ast_helper.Exp.construct (lid "None") None) ]))
    in
    Ast_helper.Str.value Nonrecursive
      [ Ast_helper.Vb.mk
          (Ast_helper.Pat.var (loc (handler_name t)))
          (function_
             [ value_param (Ast_helper.Pat.var (loc "f"));
               value_param
                 (Ast_helper.Pat.constraint_
                    (Ast_helper.Pat.var (loc "resume"))
                    (Some (Ty.to_code (Ty.Arrow (payload, result))))
                    []) ]
             (apply
                (Ast_helper.Exp.ident (deep "try_with"))
                [ ident "f";
                  unit_;
                  Ast_helper.Exp.record [deep "effc", effc] None ])) ]

  let to_code t = [declaration t; handler t]
end

module Handler = struct
  type pattern =
    | Exn of
        { exn : Exn.t;
          payload : Binding.t option
        }
    | Catch_all

  type reraise =
    { name : Name.t;
      notrace : bool
    }

  type 'body t =
    { pattern : pattern;
      body : 'body;
      reraise : reraise option
    }

  let pattern_to_code = function
    | Catch_all -> Ast_helper.Pat.any ()
    | Exn { exn; payload } ->
      let payload =
        match Exn.payload exn, payload with
        | None, None -> None
        | Some _, None -> Some ([], Ast_helper.Pat.any ())
        | Some ty, Some (binding : Binding.t) ->
          if not (Ty.equal ty binding.ty)
          then Misc.fatal_errorf "Handler: payload type mismatch";
          Some
            ( [],
              (* CR-soon selee for xclerc: see below comment about
                 constraints *)
              Ast_helper.Pat.constraint_
                (Ast_helper.Pat.var (loc (Name.to_string binding.name)))
                (Some (Ty.to_code ty))
                [] )
        | None, Some _ -> Misc.fatal_errorf "Handler: exception has no payload"
      in
      Ast_helper.Pat.construct (lid (Exn.name exn)) payload

  let to_case body_to_code { pattern; body; reraise } =
    match reraise, pattern with
    | None, _ ->
      Ast_helper.Exp.case (pattern_to_code pattern) (body_to_code body)
    | Some { name; notrace }, Exn _ ->
      let name = Name.to_string name in
      Ast_helper.Exp.case
        (Ast_helper.Pat.alias (pattern_to_code pattern) (loc name))
        (Ast_helper.Exp.let_ Immutable Nonrecursive
           [Ast_helper.Vb.mk (Ast_helper.Pat.any ()) (body_to_code body)]
           (apply
              (ident (if notrace then "raise_notrace" else "raise"))
              [ident name]))
    | Some _, Catch_all -> Misc.fatal_errorf "Handler: reraise from catch-all"
end

module Un_op = struct
  type t =
    | Neg
    | Abs
    | Succ
    | Pred
    | Sqrt
    | Round
    | Trunc
    | Ceil
    | Floor
    | Bit_not
    | Not

  let ops_for_ty (ty : Ty.t) =
    match ty with
    | Number nty ->
      let numeric = [Neg; Abs; Succ; Pred] in
      if NumberTy.is_floating_point nty
      then numeric @ [Sqrt; Round; Trunc; Ceil; Floor]
      else numeric @ [Bit_not]
    | Bool -> [Not]
    | String | Array _ | Unboxed_tuple _ | Record _ | Variant _ | Or_null _
    | Arrow _ | Unit_u ->
      Misc.fatal_errorf "Un_op.ops_for_ty: expected a numeric or boolean type"

  let to_code ty unop ~arg =
    let module_name =
      match ty with
      | Ty.Number nty -> NumberTy.to_module nty
      | Ty.Bool -> "Bool"
      | Ty.String | Ty.Array _ | Ty.Unboxed_tuple _ | Ty.Record _ | Ty.Variant _
      | Ty.Or_null _ | Ty.Arrow _ | Ty.Unit_u ->
        Misc.fatal_errorf "Un_op.to_code: expected a numeric or boolean type"
    in
    let name =
      match unop with
      | Neg -> "neg"
      | Abs -> "abs"
      | Succ -> "succ"
      | Pred -> "pred"
      | Sqrt -> "sqrt"
      | Round -> "round"
      | Trunc -> "trunc"
      | Ceil -> "ceil"
      | Floor -> "floor"
      | Bit_not -> "lognot"
      | Not -> "not"
    in
    apply (qualified_ident module_name name) [arg]
end

module Bin_op = struct
  type t =
    | Add
    | Sub
    | Mul
    | Div
    | Rem
    | Min
    | Max
    | Min_num
    | Max_num
    | Unsigned_div
    | Unsigned_rem
    | Bit_and
    | Bit_or
    | Bit_xor
    | Shift_left
    | Shift_right
    | Shift_right_logical
    | Eq
    | Ne
    | Lt
    | Le
    | Gt
    | Ge
    | Compare
    | Unsigned_compare
    | And
    | Or

  let num_binops = [Add; Sub; Mul; Div; Rem]

  (* CR-soon xclerc: Add FMA and copy_sign. FMA needs a ternary expression;
     copy_sign must avoid NaN sign arguments, whose results are unspecified. *)
  let floating_point_binops = num_binops @ [Min; Max; Min_num; Max_num]

  let integral_binops =
    num_binops
    @ [ Unsigned_div;
        Unsigned_rem;
        Bit_and;
        Bit_or;
        Bit_xor;
        Shift_left;
        Shift_right;
        Shift_right_logical ]

  let numeric_ops_for_ty (ty : Ty.t) =
    match ty with
    | Number nty ->
      if NumberTy.is_floating_point nty
      then floating_point_binops
      else integral_binops
    | Bool | String | Array _ | Unboxed_tuple _ | Record _ | Variant _
    | Or_null _ | Arrow _ | Unit_u ->
      Misc.fatal_errorf "Bin_op.numeric_ops_for_ty: expected a numeric type"

  let compare_ops_for_ty (ty : Ty.t) =
    match ty with
    | Number nty ->
      if NumberTy.is_floating_point nty
      then [Compare]
      else [Compare; Unsigned_compare]
    | Bool | String -> [Compare]
    | Array _ | Unboxed_tuple _ | Record _ | Variant _ | Or_null _ | Arrow _
    | Unit_u ->
      Misc.fatal_errorf "Bin_op.compare_ops_for_ty: expected a scalar type"

  let to_code ty binop ~lhs ~rhs =
    let module_name =
      match ty with
      | Ty.Number nty -> NumberTy.to_module nty
      | Ty.Bool -> "Bool"
      | Ty.String -> "String"
      | Ty.Array _ | Ty.Unboxed_tuple _ | Ty.Record _ | Ty.Variant _
      | Ty.Or_null _ | Ty.Arrow _ | Ty.Unit_u ->
        Misc.fatal_errorf "Bin_op.to_code: unexpected aggregate"
    in
    let call name = apply (qualified_ident module_name name) [lhs; rhs] in
    match binop with
    | Add -> call "add"
    | Sub -> call "sub"
    | Mul -> call "mul"
    | Div -> call "div"
    | Rem -> call "rem"
    | Min -> call "min"
    | Max -> call "max"
    | Min_num -> call "min_num"
    | Max_num -> call "max_num"
    | Unsigned_div -> call "unsigned_div"
    | Unsigned_rem -> call "unsigned_rem"
    | Bit_and -> call "logand"
    | Bit_or -> call "logor"
    | Bit_xor -> call "logxor"
    | Shift_left -> call "shift_left"
    | Shift_right -> call "shift_right"
    | Shift_right_logical -> call "shift_right_logical"
    | Eq -> call "equal"
    | Ne -> apply (qualified_ident "Bool" "not") [call "equal"]
    | Lt -> op "<" [call "compare"; int 0]
    | Le -> op "<=" [call "compare"; int 0]
    | Gt -> op ">" [call "compare"; int 0]
    | Ge -> op ">=" [call "compare"; int 0]
    | Compare -> call "compare"
    | Unsigned_compare -> (
      match ty with
      | Ty.Number { base = Int; unboxed = false } ->
        (* [Int] has no [unsigned_compare]. Flipping the sign bit maps unsigned
           order to signed order without changing the operand width. *)
        let flip_sign expr =
          apply
            (qualified_ident "Int" "logxor")
            [expr; qualified_ident "Int" "min_int"]
        in
        apply (qualified_ident "Int" "compare") [flip_sign lhs; flip_sign rhs]
      | _ -> call "unsigned_compare")
    | And -> op "&&" [lhs; rhs]
    | Or -> op "||" [lhs; rhs]
end

module Inline = struct
  type t =
    | Never
    | Always
    | Default

  let to_attributes inline =
    let attribute payload =
      [ Ast_helper.Attr.mk (loc "inline")
          (PStr [Ast_helper.Str.eval (ident payload)]) ]
    in
    match inline with
    | Default -> []
    | Never -> attribute "never"
    | Always -> attribute "always"
end

module Gc_call = struct
  type t =
    | Minor
    | Major_slice
    | Major
    | Full_major
    | Compact

  let to_code t =
    let call name arg = apply (qualified_ident "Gc" name) [arg] in
    match t with
    | Minor -> call "minor" unit_
    | Major_slice -> apply (ident "ignore") [call "major_slice" (int 0)]
    | Major -> call "major" unit_
    | Full_major -> call "full_major" unit_
    | Compact -> call "compact" unit_
end

module Byte_access = struct
  type width =
    | W8
    | W16
    | W32
    | W64

  type endianness =
    | Little
    | Big
    | Native

  type t =
    { width : width;
      signed : bool;
      endianness : endianness
    }

  let all =
    let endiannesses = [Little; Big; Native] in
    let with_endianness width signed =
      List.map (fun endianness -> { width; signed; endianness }) endiannesses
    in
    [ { width = W8; signed = false; endianness = Native };
      { width = W8; signed = true; endianness = Native } ]
    @ with_endianness W16 false @ with_endianness W16 true
    @ with_endianness W32 true @ with_endianness W64 true

  let size t = match t.width with W8 -> 1 | W16 -> 2 | W32 -> 4 | W64 -> 8

  let ty t =
    match t.width with
    | W8 | W16 -> NumberTy.boxed Int
    | W32 -> NumberTy.boxed Int32
    | W64 -> NumberTy.boxed Int64

  (* The name of the function of [String] or [Bytes] for [prefix], which is
     ["get"] or ["set"]. *)
  let function_name t ~prefix =
    let sign = if t.signed then "int" else "uint" in
    let endianness =
      match t.endianness with Little -> "le" | Big -> "be" | Native -> "ne"
    in
    match t.width with
    | W8 -> Format.sprintf "%s_%s8" prefix sign
    | W16 -> Format.sprintf "%s_%s16_%s" prefix sign endianness
    | W32 -> Format.sprintf "%s_int32_%s" prefix endianness
    | W64 -> Format.sprintf "%s_int64_%s" prefix endianness

  let zero t =
    Number.to_code ~unboxed:false (Number.of_integral_bits (ty t).base 0L)

  (* [access (index')] if the access fits in [length] bytes, where [index'] is
     [index] brought into range, and [otherwise] if not. [limit] is the name of
     a variable. *)
  let checked t ~limit ~length ~index ~access ~otherwise =
    let in_range =
      op "mod" [op "land" [index; ident "max_int"]; op "+" [ident limit; int 1]]
    in
    Ast_helper.Exp.let_ Immutable Nonrecursive
      [ Ast_helper.Vb.mk
          (Ast_helper.Pat.var (loc limit))
          (op "-" [length; int (size t)]) ]
      (Ast_helper.Exp.ifthenelse
         (op ">=" [ident limit; int 0])
         (access in_range) otherwise)
end

module Poly_op = struct
  type t =
    | Compare
    | Equal
    | Less_than
    | Less_equal

  (* The function that applies the comparison without being inlined. *)
  let opaque_name = function
    | Compare -> "poly_compare"
    | Equal -> "poly_equal"
    | Less_than -> "poly_less_than"
    | Less_equal -> "poly_less_equal"

  let name = function
    | Compare -> "compare"
    | Equal -> "="
    | Less_than -> "<"
    | Less_equal -> "<="

  let opaque_definitions =
    List.map
      (fun op ->
        let param name = value_param (Ast_helper.Pat.var (loc name)) in
        Ast_helper.Str.value Nonrecursive
          [ Ast_helper.Vb.mk
              ~attrs:(Inline.to_attributes Never)
              (Ast_helper.Pat.var (loc (opaque_name op)))
              (function_
                 [param "x"; param "y"]
                 (apply (ident (name op)) [ident "x"; ident "y"])) ])
      [Compare; Equal; Less_than; Less_equal]
end

let typed_param ?(local = false) ({ name; ty; _ } : Binding.t) =
  value_param
    (Ast_helper.Pat.constraint_
       (Ast_helper.Pat.var (loc (Name.to_string name)))
       (Some (Ty.to_code ty))
       (if local then [loc (Parsetree.Pmode "local")] else []))

module Expr = struct
  (* CR-soon xclerc: Currently this type is constructed manually, but that is a
     mistake, as we can create for example a [Bin_op] with invalid types. To
     mitigate, we should make [t] private and add smart constructors. *)
  type t =
    | Const of
        { number : Number.t;
          unboxed : bool
        }
    | Bool_const of bool
    | String_const of string
    | Unit_u_const
    | String_length of t
    | Bounded_string_concat of
        { lhs : t;
          rhs : t;
          result_name : Name.t;
          max_length : int
        }
    | Assert_false
    | Let of
        { name : Name.t;
          expr : t;
          body : t
        }
    | If of
        { condition : t;
          if_true : t;
          if_false : t
        }
    | Read of place
    | Array_literal of t list
    | Array_make of
        { dimensions : int list;
          init_name : Name.t;
          init : t
        }
    | Unboxed_tuple of t list
    | Record of Ty.record * t list
    | Record_update of Ty.record * t * Ty.field * t
    | Record_convert of
        { from : Ty.record;
          to_unboxed : bool;
          source_name : Name.t;
          expr : t
        }
    | Construct of
        { sum : Sum.t;
          constructor : Ty.constructor;
          args : t list
        }
    | Match of
        { ty : Ty.t;
          scrutinee : t;
          cases : case list;
          exception_cases : t Handler.t list
        }
    | Opaque of t
    | Un_op of
        { ty : Ty.t;
          op : Un_op.t;
          arg : t
        }
    | Bin_op of
        { ty : Ty.t;
          op : Bin_op.t;
          lhs : t;
          rhs : t
        }
    | Convert of
        { expr : t;
          from : NumberTy.t;
          to_ : NumberTy.t
        }
    | Call_toplevel of
        { fun_name : Name.t;
          args : t list
        }
    | Raise of raise
    | Try of
        { ty : Ty.t;
          body : t;
          handlers : t Handler.t list
        }
    | Lambda of
        { params : Binding.t list;
          inline : Inline.t;
          body : t;
          result_ty : Ty.t
        }
    | Apply of
        { func : t;
          args : t list
        }
    | Let_rec of
        { functions : (Name.t * t) list;
          global : bool;
          body : t
        }
    | Perform of
        { eff : Eff.t;
          arg : t
        }
    | Handle of
        { eff : Eff.t;
          ty : Ty.t;
          body : t;
          resume : t
        }
    | Let_stack_function of
        { name : Name.t;
          lambda : t;
          body : t
        }
    | Apply_stack_function of
        { name : Name.t;
          args : t list
        }
    | Gc of
        { call : Gc_call.t;
          body : t
        }
    | String_load of
        { access : Byte_access.t;
          string : t;
          index : t;
          name : Name.t
        }
    | Bytes_store of
        { access : Byte_access.t;
          string : t;
          index : t;
          value : t;
          load : Byte_access.t option;
          name : Name.t
        }
    | Atomic_ops of
        { init : t;
          ops : atomic_op list;
          name : Name.t
        }
    | Poly_compare of
        { ty : Ty.t;
          op : Poly_op.t;
          lhs : t;
          rhs : t;
          opaque : bool
        }
    | Array_copy of t
    | Array_split of
        { array : t;
          length : int;
          split : int;
          name : Name.t
        }
    | Stack of t
    | Nontail of t

  and atomic_op =
    | Atomic_get
    | Atomic_set of t
    | Atomic_exchange of t
    | Atomic_compare_and_set of
        { expected : t;
          desired : t
        }
    | Atomic_compare_exchange of
        { expected : t;
          desired : t
        }
    | Atomic_fetch_and_add of t
    | Atomic_add of t
    | Atomic_sub of t
    | Atomic_logand of t
    | Atomic_logor of t
    | Atomic_logxor of t
    | Atomic_incr
    | Atomic_decr

  and raise =
    { exn : Exn.t;
      payload : t option;
      notrace : bool
    }

  and case =
    { pattern : pattern;
      guard : t option;
      body : t
    }

  and pattern =
    | P_any
    | P_var of Name.t
    | P_literal of t
    | P_construct of Sum.t * Ty.constructor * pattern list
    | P_tuple of pattern list
    | P_record of Ty.record * (Ty.field * pattern) list
    | P_or of pattern * pattern

  and place =
    | Variable of Name.t
    | Field of place * Ty.record * Ty.field
    | Element of place * t list
    | Unboxed_tuple_component of
        { tuple : place;
          arity : int;
          index : int;
          name : Name.t
        }

  let convert_num expr ~(from : NumberTy.t) ~(to_ : NumberTy.t) =
    if NumberTy.equal from to_
    then expr
    else apply (ident (NumberTy.converter_name ~from ~to_)) [expr]

  let bind name expr body =
    let name = Name.to_string name in
    Ast_helper.Exp.let_ Immutable Nonrecursive
      [Ast_helper.Vb.mk (Ast_helper.Pat.var (loc name)) expr]
      (body (ident name))

  let bind_suffixed name suffix expr body =
    bind (Name.of_string (Name.to_string name ^ suffix)) expr body

  (* CR-soon xclerc for xclerc: the constraint always sends the expression
     through the type checker's expected-type path. Consider sometimes omitting
     it, e.g. under a swarm flag, so that plain inference is exercised too;
     generated constructor and field names are unique, so disambiguation does
     not require it. *)
  let constrain ty expr =
    Ast_helper.Exp.constraint_ expr (Some (Ty.to_code ty)) []

  let field_code (record : Ty.record) field receiver =
    let project =
      if record.unboxed
      then Ast_helper.Exp.unboxed_field
      else Ast_helper.Exp.field
    in
    project
      (constrain (Ty.Record record) receiver)
      (lid (Ty.field_name record field))

  let record_code (record : Ty.record) fields source =
    let make =
      if record.unboxed
      then Ast_helper.Exp.record_unboxed_product
      else Ast_helper.Exp.record
    in
    constrain (Ty.Record record) (make fields source)

  let rec pattern_to_code = function
    | P_any -> Ast_helper.Pat.any ()
    | P_var name -> Ast_helper.Pat.var (loc (Name.to_string name))
    | P_literal (Const { number; unboxed = false }) -> Number.to_pattern number
    | P_literal (Bool_const b) ->
      Ast_helper.Pat.construct (lid (Bool.to_string b)) None
    | P_literal (String_const s) ->
      Ast_helper.Pat.constant (Ast_helper.Const.string s)
    | P_literal _ -> Misc.fatal_errorf "Literal: expected a constant"
    | P_construct (sum, constructor, args) ->
      Sum.constructor_pattern_of_patterns sum constructor
        (List.map pattern_to_code args)
    | P_tuple components ->
      Ast_helper.Pat.unboxed_tuple
        (List.map (fun pattern -> None, pattern_to_code pattern) components)
        Closed
    | P_record (record, fields) ->
      if List.is_empty fields then Misc.fatal_errorf "Record: no fields";
      let make =
        if record.unboxed
        then Ast_helper.Pat.record_unboxed_product
        else Ast_helper.Pat.record
      in
      make
        (List.map
           (fun (field, pattern) ->
             lid (Ty.field_name record field), pattern_to_code pattern)
           fields)
        Open
    | P_or (left, right) ->
      Ast_helper.Pat.or_ (pattern_to_code left) (pattern_to_code right)

  let rec to_code : t -> Parsetree.expression = function
    | Const { number; unboxed } -> Number.to_code ~unboxed number
    | Bool_const b -> Ast_helper.Exp.construct (lid (Bool.to_string b)) None
    | String_const s -> Ast_helper.Exp.constant (Ast_helper.Const.string s)
    | Unit_u_const -> Ast_helper.Exp.unboxed_unit ()
    | String_length expr ->
      apply (qualified_ident "String" "length") [to_code expr]
    | Bounded_string_concat { lhs; rhs; result_name; max_length } ->
      bind result_name
        (apply (qualified_ident "String" "cat") [to_code lhs; to_code rhs])
        (fun result ->
          Ast_helper.Exp.ifthenelse
            (op "<="
               [ apply (qualified_ident "String" "length") [result];
                 int max_length ])
            result
            (Some
               (apply
                  (qualified_ident "String" "sub")
                  [result; int 0; int max_length])))
    | Assert_false ->
      Ast_helper.Exp.assert_ (Ast_helper.Exp.construct (lid "false") None)
    | Let { name; expr; body } ->
      bind name (to_code expr) (fun _ -> to_code body)
    | If { condition; if_true; if_false } ->
      Ast_helper.Exp.ifthenelse (to_code condition) (to_code if_true)
        (Some (to_code if_false))
    | Read place -> place_to_code place
    | Array_literal elements ->
      Ast_helper.Exp.array Mutable (List.map to_code elements)
    | Array_make { dimensions; init_name; init } ->
      bind init_name (to_code init) (fun initial_value ->
          let rec make = function
            | [] -> Misc.fatal_errorf "Array_make: no dimensions"
            | [size] -> apply (ident "array_make") [int size; initial_value]
            | size :: rest ->
              apply
                (qualified_ident "Array" "init")
                [ int size;
                  function_ [value_param (Ast_helper.Pat.any ())] (make rest) ]
          in
          make dimensions)
    | Unboxed_tuple components ->
      Ast_helper.Exp.unboxed_tuple
        (List.map (fun expr -> None, to_code expr) components)
    | Record (record, values) ->
      if List.length record.fields <> List.length values
      then Misc.fatal_errorf "Record: incorrect number of fields";
      let fields =
        List.map2
          (fun field value -> lid (Ty.field_name record field), to_code value)
          record.fields values
      in
      record_code record fields None
    | Record_update (record, source, field, value) ->
      record_code record
        [lid (Ty.field_name record field), to_code value]
        (Some (constrain (Ty.Record record) (to_code source)))
    | Record_convert { from; to_unboxed; source_name; expr } ->
      let target = { from with Ty.unboxed = to_unboxed } in
      bind source_name
        (constrain (Ty.Record from) (to_code expr))
        (fun source ->
          let fields =
            List.map
              (fun field ->
                lid (Ty.field_name target field), field_code from field source)
              from.fields
          in
          record_code target fields None)
    | Construct { sum; constructor; args } ->
      if List.length args <> List.length constructor.args
      then Misc.fatal_errorf "Constructor: incorrect number of arguments";
      let values = List.map to_code args in
      let arg =
        match values with
        | [] -> None
        | [value] -> Some value
        | values ->
          Some
            (Ast_helper.Exp.tuple (List.map (fun value -> None, value) values))
      in
      Ast_helper.Exp.construct (lid (Sum.constructor_name sum constructor)) arg
    | Match { ty; scrutinee; cases; exception_cases } ->
      let case { pattern; guard; body } =
        Ast_helper.Exp.case (pattern_to_code pattern)
          ?guard:(Option.map to_code guard) (to_code body)
      in
      let exception_case handler =
        let case = Handler.to_case to_code handler in
        { case with
          Parsetree.pc_lhs = Ast_helper.Pat.exception_ case.Parsetree.pc_lhs
        }
      in
      Ast_helper.Exp.match_
        (constrain ty (to_code scrutinee))
        (List.map case cases @ List.map exception_case exception_cases)
    | Opaque expr ->
      apply (qualified_ident "Sys" "opaque_identity") [to_code expr]
    | Un_op { ty; op; arg } -> Un_op.to_code ty op ~arg:(to_code arg)
    | Bin_op { ty; op; lhs; rhs } ->
      Bin_op.to_code ty op ~lhs:(to_code lhs) ~rhs:(to_code rhs)
    | Convert { expr; from; to_ } -> convert_num (to_code expr) ~from ~to_
    | Call_toplevel { fun_name; args } ->
      let args = match args with [] -> [unit_] | _ -> List.map to_code args in
      apply (ident (Name.to_string fun_name)) args
    | Raise raise -> raise_to_code raise
    | Try { ty; body; handlers } ->
      if List.is_empty handlers then Misc.fatal_errorf "Try: no handlers";
      constrain ty
        (Ast_helper.Exp.try_ (to_code body)
           (List.map (Handler.to_case to_code) handlers))
    | Lambda { params; inline; body; result_ty } ->
      if List.is_empty params then Misc.fatal_errorf "Lambda: no parameters";
      let lambda =
        function_
          (List.map typed_param params)
          (constrain result_ty (to_code body))
      in
      { lambda with pexp_attributes = Inline.to_attributes inline }
    | Apply { func; args } ->
      if List.is_empty args then Misc.fatal_errorf "Apply: no arguments";
      apply (to_code func) (List.map to_code args)
    | Let_rec { functions; global; body } ->
      if List.is_empty functions then Misc.fatal_errorf "Let_rec: no functions";
      let modes = if global then [loc (Parsetree.Pmode "global")] else [] in
      let binding (name, lambda) =
        match lambda with
        | Lambda _ ->
          Ast_helper.Vb.mk ~modes
            (Ast_helper.Pat.var (loc (Name.to_string name)))
            (to_code lambda)
        | _ -> Misc.fatal_errorf "Let_rec: expected a function"
      in
      Ast_helper.Exp.let_ Immutable Recursive
        (List.map binding functions)
        (to_code body)
    | Perform { eff; arg } ->
      apply
        (qualified_ident "Effect" "perform")
        [ Ast_helper.Exp.construct
            (lid (Eff.constructor_name eff))
            (Some (to_code arg)) ]
    | Handle { eff; ty; body; resume } ->
      constrain ty
        (apply
           (ident (Eff.handler_name eff))
           [ function_
               [value_param (Ast_helper.Pat.construct (lid "()") None)]
               (constrain ty (to_code body));
             to_code resume ])
    | Let_stack_function { name; lambda; body } -> (
      match lambda with
      | Lambda _ ->
        bind name
          (Ast_helper.Exp.stack (to_code lambda))
          (fun _ -> to_code body)
      | _ -> Misc.fatal_errorf "Let_stack_function: expected a function")
    | Apply_stack_function { name; args } ->
      if List.is_empty args
      then Misc.fatal_errorf "Apply_stack_function: no arguments";
      let application =
        apply (ident (Name.to_string name)) (List.map to_code args)
      in
      { application with
        pexp_attributes = [Ast_helper.Attr.mk (loc "nontail") (PStr [])]
      }
    | Gc { call; body } ->
      Ast_helper.Exp.sequence (Gc_call.to_code call) (to_code body)
    | String_load { access; string; index; name } ->
      bind_suffixed name "_index" (to_code index) (fun index ->
          bind_suffixed name "_string" (to_code string) (fun string ->
              Byte_access.checked access
                ~limit:(Name.to_string name ^ "_limit")
                ~length:(apply (qualified_ident "String" "length") [string])
                ~index
                ~access:(fun index ->
                  apply
                    (qualified_ident "String"
                       (Byte_access.function_name access ~prefix:"get"))
                    [string; index])
                ~otherwise:(Some (Byte_access.zero access))))
    | Bytes_store { access; string; index; value; load; name } ->
      let length bytes = apply (qualified_ident "Bytes" "length") [bytes] in
      bind_suffixed name "_value" (to_code value) (fun value ->
          bind_suffixed name "_index" (to_code index) (fun index ->
              bind_suffixed name "_bytes"
                (apply (qualified_ident "Bytes" "of_string") [to_code string])
                (fun bytes ->
                  let store =
                    Byte_access.checked access
                      ~limit:(Name.to_string name ^ "_limit")
                      ~length:(length bytes) ~index
                      ~access:(fun index ->
                        apply
                          (qualified_ident "Bytes"
                             (Byte_access.function_name access ~prefix:"set"))
                          [bytes; index; value])
                      ~otherwise:None
                  in
                  let result =
                    match load with
                    | None ->
                      (* The bytes are not written to after this. *)
                      apply (qualified_ident "Bytes" "unsafe_to_string") [bytes]
                    | Some load ->
                      Byte_access.checked load
                        ~limit:(Name.to_string name ^ "_load_limit")
                        ~length:(length bytes) ~index
                        ~access:(fun index ->
                          apply
                            (qualified_ident "Bytes"
                               (Byte_access.function_name load ~prefix:"get"))
                            [bytes; index])
                        ~otherwise:(Some (Byte_access.zero load))
                  in
                  Ast_helper.Exp.sequence store result)))
    | Atomic_ops { init; ops; name } ->
      bind_suffixed name "_atomic"
        (apply (qualified_ident "Atomic" "make") [to_code init])
        (fun atomic ->
          let call name args =
            apply (qualified_ident "Atomic" name) (atomic :: args)
          in
          (* A result is combined with the ones before it, in [result]. *)
          let result_name = Name.to_string name ^ "_result" in
          let result = ident result_name in
          let bind_result expr body =
            Ast_helper.Exp.let_ Immutable Nonrecursive
              [Ast_helper.Vb.mk (Ast_helper.Pat.var (loc result_name)) expr]
              body
          in
          let combine expr =
            apply
              (qualified_ident "Int" "add")
              [apply (qualified_ident "Int" "mul") [result; int 31]; expr]
          in
          let int_result expr body = bind_result (combine expr) body in
          let bool_result expr body =
            int_result (apply (qualified_ident "Bool" "to_int") [expr]) body
          in
          let op_to_code op body =
            match op with
            | Atomic_get -> int_result (call "get" []) body
            | Atomic_set value ->
              Ast_helper.Exp.sequence (call "set" [to_code value]) body
            | Atomic_exchange value ->
              int_result (call "exchange" [to_code value]) body
            | Atomic_compare_and_set { expected; desired } ->
              bool_result
                (call "compare_and_set" [to_code expected; to_code desired])
                body
            | Atomic_compare_exchange { expected; desired } ->
              int_result
                (call "compare_exchange" [to_code expected; to_code desired])
                body
            | Atomic_fetch_and_add value ->
              int_result (call "fetch_and_add" [to_code value]) body
            | Atomic_add value ->
              Ast_helper.Exp.sequence (call "add" [to_code value]) body
            | Atomic_sub value ->
              Ast_helper.Exp.sequence (call "sub" [to_code value]) body
            | Atomic_logand value ->
              Ast_helper.Exp.sequence (call "logand" [to_code value]) body
            | Atomic_logor value ->
              Ast_helper.Exp.sequence (call "logor" [to_code value]) body
            | Atomic_logxor value ->
              Ast_helper.Exp.sequence (call "logxor" [to_code value]) body
            | Atomic_incr -> Ast_helper.Exp.sequence (call "incr" []) body
            | Atomic_decr -> Ast_helper.Exp.sequence (call "decr" []) body
          in
          bind_result (int 0)
            (List.fold_right op_to_code ops (combine (call "get" []))))
    | Poly_compare { ty; op; lhs; rhs; opaque } ->
      let name = if opaque then Poly_op.opaque_name op else Poly_op.name op in
      apply (ident name) [constrain ty (to_code lhs); to_code rhs]
    | Array_copy array -> apply (qualified_ident "Array" "copy") [to_code array]
    | Array_split { array; length; split; name } ->
      bind name (to_code array) (fun array ->
          let sub pos length =
            apply (qualified_ident "Array" "sub") [array; int pos; int length]
          in
          apply
            (qualified_ident "Array" "append")
            [sub 0 split; sub split (length - split)])
    | Stack expr -> Ast_helper.Exp.stack (to_code expr)
    | Nontail expr ->
      { (to_code expr) with
        pexp_attributes = [Ast_helper.Attr.mk (loc "nontail") (PStr [])]
      }

  and raise_to_code { exn; payload; notrace } =
    let payload =
      match Exn.payload exn, payload with
      | None, None -> None
      | Some _, Some payload -> Some (to_code payload)
      | Some _, None | None, Some _ ->
        Misc.fatal_errorf "Raise: payload does not match the exception"
    in
    apply
      (ident (if notrace then "raise_notrace" else "raise"))
      [Ast_helper.Exp.construct (lid (Exn.name exn)) payload]

  and place_to_code = function
    | Variable name -> ident (Name.to_string name)
    | Field (parent, record, field) ->
      field_code record field (place_to_code parent)
    | Element (parent, indices) ->
      List.fold_left
        (fun array index -> apply (ident "array_get") [array; to_code index])
        (place_to_code parent) indices
    | Unboxed_tuple_component { tuple; arity; index; name } ->
      let name = Name.to_string name in
      let pattern =
        Ast_helper.Pat.unboxed_tuple
          (List.init arity (fun i ->
               ( None,
                 if i = index
                 then Ast_helper.Pat.var (loc name)
                 else Ast_helper.Pat.any () )))
          Closed
      in
      Ast_helper.Exp.let_ Immutable Nonrecursive
        [Ast_helper.Vb.mk pattern (place_to_code tuple)]
        (ident name)

  let assignment_to_code place value =
    match place with
    | Variable name ->
      Ast_helper.Exp.setinstvar (loc (Name.to_string name)) (to_code value)
    | Field (parent, record, field) ->
      if record.unboxed || not field.is_mutable
      then Misc.fatal_errorf "Assign: field is not mutable";
      Ast_helper.Exp.setfield
        (constrain (Ty.Record record) (place_to_code parent))
        (lid (Ty.field_name record field))
        (to_code value)
    | Element (parent, indices) ->
      let rec set array = function
        | [] -> Misc.fatal_errorf "Assign: no array indices"
        | [index] ->
          apply (ident "array_set") [array; to_code index; to_code value]
        | index :: rest ->
          set (apply (ident "array_get") [array; to_code index]) rest
      in
      set (place_to_code parent) indices
    | Unboxed_tuple_component _ ->
      Misc.fatal_errorf "Assign: unboxed tuple components are immutable"
end

module Place = struct
  type t = Expr.place =
    | Variable of Name.t
    | Field of t * Ty.record * Ty.field
    | Element of t * Expr.t list
    | Unboxed_tuple_component of
        { tuple : t;
          arity : int;
          index : int;
          name : Name.t
        }

  let to_code = Expr.place_to_code
end

module Statement = struct
  type t =
    | Assign of Place.t * Expr.t
    | Seq of t list
    | If of Expr.t * t * t
    | Let of Binding.t * Expr.t * t
    | Bounded_loop of
        { var : Name.t;
          init : Expr.t;
          bound : Expr.t;
          stride : int;
          for_loop : bool;
          body : t
        }
    | Raise of Expr.raise
    | Try of
        { body : t;
          handlers : t Handler.t list
        }
    | Gc of Gc_call.t
    | Array_blit of
        { src : Expr.t;
          src_pos : int;
          dst : Place.t;
          dst_pos : int;
          length : int;
          stdlib : bool
        }
    | Array_fill of
        { array : Place.t;
          pos : int;
          length : int;
          value : Expr.t
        }

  let let_binding ({ name; ty; is_mutable } : Binding.t) expr body =
    let mutability = if is_mutable then Mutable else Immutable in
    Ast_helper.Exp.let_ mutability Nonrecursive
      [ Ast_helper.Vb.mk
          (Ast_helper.Pat.constraint_
             (Ast_helper.Pat.var (loc (Name.to_string name)))
             (Some (Ty.to_code ty))
             [])
          expr ]
      body

  let sequence statement = function
    | Seq statements -> Seq (statement :: statements)
    | rest -> Seq [statement; rest]

  let rec to_code : t -> Parsetree.expression = function
    | Assign (place, expr) -> Expr.assignment_to_code place expr
    | Bounded_loop { var; init; bound; stride; for_loop = true; body } ->
      let direction =
        match stride with
        | 1 -> Upto
        | -1 -> Downto
        | _ -> Misc.fatal_errorf "Bounded_loop: stride of a for loop"
      in
      Ast_helper.Exp.for_
        (Ast_helper.Pat.var (loc (Name.to_string var)))
        (Expr.to_code init) (Expr.to_code bound) direction (to_code body)
    | Bounded_loop { var; init; bound; stride; for_loop = false; body } ->
      if stride = 0 then Misc.fatal_errorf "Bounded_loop: zero stride";
      let name = Name.to_string var in
      let bound_name = name ^ "_bound" in
      let comparison = if stride > 0 then "<=" else ">=" in
      let_binding
        { Binding.name = var;
          ty = Ty.Number (NumberTy.boxed Int);
          is_mutable = true
        }
        (Expr.to_code init)
        (Ast_helper.Exp.let_ Immutable Nonrecursive
           [ Ast_helper.Vb.mk
               (Ast_helper.Pat.var (loc bound_name))
               (Expr.to_code bound) ]
           (Ast_helper.Exp.while_
              (op comparison [ident name; ident bound_name])
              (Ast_helper.Exp.sequence (to_code body)
                 (Ast_helper.Exp.setinstvar (loc name)
                    (op "+" [ident name; int stride])))))
    | Let (binding, expr, body) ->
      let_binding binding (Expr.to_code expr) (to_code body)
    | Seq statements ->
      (* A trailing [raise] is not followed by [()], as the statement would
         never be reached. *)
      let rec sequence = function
        | [] -> unit_
        | [Raise raise] -> Expr.raise_to_code raise
        | statement :: rest ->
          Ast_helper.Exp.sequence (to_code statement) (sequence rest)
      in
      sequence statements
    | If (condition, if_true, if_false) ->
      Ast_helper.Exp.ifthenelse (Expr.to_code condition) (to_code if_true)
        (Some (to_code if_false))
    | Raise raise -> Expr.raise_to_code raise
    | Try { body; handlers } ->
      if List.is_empty handlers then Misc.fatal_errorf "Try: no handlers";
      Ast_helper.Exp.try_ (to_code body)
        (List.map (Handler.to_case to_code) handlers)
    | Gc call -> Gc_call.to_code call
    | Array_blit { src; src_pos; dst; dst_pos; length; stdlib } ->
      apply
        (if stdlib then qualified_ident "Array" "blit" else ident "array_blit")
        [ Expr.to_code src;
          int src_pos;
          Place.to_code dst;
          int dst_pos;
          int length ]
    | Array_fill { array; pos; length; value } ->
      apply
        (qualified_ident "Array" "fill")
        [Place.to_code array; int pos; int length; Expr.to_code value]
end

module Function = struct
  type t =
    { name : Name.t;
      params : Binding.t list;
      inline : Inline.t;
      body : Statement.t;
      return_ty : Ty.t;
      result : Expr.t;
      raises : Exn.t list;
      local_params : Name.t list;
      returns_local : bool
    }

  let to_code
      { name;
        params;
        inline;
        body;
        return_ty;
        result;
        raises = _;
        local_params;
        returns_local
      } =
    let function_params =
      match params with
      | [] -> [value_param (Ast_helper.Pat.construct (lid "()") None)]
      | _ ->
        List.map
          (fun (param : Binding.t) ->
            typed_param param
              ~local:(List.exists (Name.equal param.name) local_params))
          params
    in
    let result =
      Ast_helper.Exp.constraint_ (Expr.to_code result)
        (Some (Ty.to_code return_ty))
        []
    in
    let result =
      if returns_local
      then
        Ast_helper.Exp.apply
          (Ast_helper.Exp.extension (loc "extension.exclave", PStr []))
          [Nolabel, result]
      else result
    in
    let body = Ast_helper.Exp.sequence (Statement.to_code body) result in
    let body =
      List.fold_right
        (fun (binding : Binding.t) body ->
          Statement.let_binding binding
            (ident (Name.to_string binding.name))
            body)
        params body
    in
    Ast_helper.Str.value Nonrecursive
      [ Ast_helper.Vb.mk
          ~attrs:(Inline.to_attributes inline)
          (Ast_helper.Pat.var (loc (Name.to_string name)))
          (function_ function_params body) ]
end
