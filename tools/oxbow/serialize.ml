(* Serialize a Lean constructor to JSON by tagging its constructor name. *)
let tag (lean_ctor_name : string) (contents : Json.t) : Json.t =
  Json.Object [(lean_ctor_name, contents)]

let string (s : string) : Json.t = Json.String s

let bool (b : bool) : Json.t = if b then Json.True else Json.False

let array (f : 'a -> Json.t) (l : 'a list) : Json.t =
  Json.Array (List.map f l)

let option (f : 'a -> Json.t) : 'a option -> Json.t = function
  | None -> Json.Null
  | Some a -> f a

let kind : Model.Kind.t -> Json.t = function
  | Val -> Json.String "Val"
  | Type -> Json.String "Type"
  | Module -> Json.String "Module"
  | Module_type -> Json.String "ModuleType"
  | Law -> Json.String "Law"
  | Extension_constructor -> Json.String "ExtensionConstructor"

let named (f : 'a -> Json.t) ({ kind = k; name; item } : 'a Model.named)
    : Json.t =
  Json.Object [ "kind", kind k; "name", string name; "item", f item ]

let bytes (s : string) : Json.t =
  array (fun c -> Json.int (Char.code c)) (List.of_seq (String.to_seq s))

let global_module_name (name : Global_module.Name.t) : Json.t =
  name |> Global_module.Name.to_string |> string

let ident (id : Ident.t) : Json.t = string (Ident.unique_name id)

let mutability : Model.Expr.mutability -> Json.t = function
  | Immutable -> Json.String "immutable"
  | Mutable -> Json.String "mutable"

let array_kind (kind : Model.Layout.array_kind) : Json.t =
  Json.String
    begin match kind with
    | Floats -> "floats"
    | General_values -> "generalValues"
    | Immediates -> "immediates"
    | Non_floats -> "nonFloats"
    end

let bit_width_32_or_64 (bit_width : Model.Layout.bit_width_32_or_64) : Json.t =
  Json.String
    begin match bit_width with
    | Bit_width_32 -> "bitWidth32"
    | Bit_width_64 -> "bitWidth64"
    end

let bit_width_32_or_64_or_native
    : Model.Layout.bit_width_32_or_64_or_native -> Json.t = function
  | Native_bit_width -> Json.String "nativeBitWidth"
  | Platform_independent bit_width ->
    bit_width_32_or_64 bit_width |> tag "bitWidth" |> tag "platformIndependent"

let value_kind_nullability (nullability : Model.Layout.nullability) : Json.t =
  Json.String
    begin match nullability with
    | Nullable -> "nullable"
    | Non_null -> "nonNull"
    end

let rec value_kind ({ non_null; nullability } : Model.Layout.value_kind)
    : Json.t =
  Json.Object
    [ "nullability", value_kind_nullability nullability
    ; "nonNull", non_null_value_kind non_null
    ]

and non_null_value_kind : Model.Layout.non_null_value_kind -> Json.t = function
  | Array kind -> array_kind kind |> tag "kind" |> tag "array"
  | Boxed_float { bit_width } ->
    bit_width_32_or_64 bit_width |> tag "bitWidth" |> tag "boxedFloat"
  | Boxed_int { bit_width } ->
    bit_width_32_or_64_or_native bit_width |> tag "bitWidth" |> tag "boxedInt"
  | General_value -> Json.String "generalValue"
  | Immediate -> Json.String "immediate"
  | Variant { blocks; immediates } ->
    Json.Object
      [ ( "immediates"
        , immediates |> array (fun i -> Json.int i |> tag "bitsAboveLsb")
        )
      ; ( "blockCtorKinds"
        , blocks |> array block_constructor_kind
        )
      ]
    |> tag "variant"

and block_constructor_kind
    ({ tag = block_tag; shape } : Model.Layout.block_constructor_kind) : Json.t =
  Json.Object
    [ "tag", Json.int block_tag
    ; "shape", block_constructor_shape shape
    ]

and block_constructor_shape
    : Model.Layout.block_constructor_shape -> Json.t = function
  | Undetermined -> Json.String "undetermined"
  | Uniform value_kinds ->
    value_kinds |> array value_kind |> tag "valueKinds" |> tag "uniform"

let expr_layout : Model.Layout.t -> Json.t = function
  | Top -> Json.String "top"
  | Value { value_kind = v } -> value_kind v |> tag "valueKind" |> tag "value"
  | Void -> Json.String "void"

let parameter_layout : Model.Layout.parameter -> Json.t = function
  | Fixed_layout layout -> expr_layout layout |> tag "layout" |> tag "fixedLayout"
  | Layout_polymorphic -> Json.String "layoutPolymorphic"

let predef : Model.Type.predef -> Json.t = function
  | Addr -> Json.String "addr"
  | Addr_imm -> Json.String "addrImm"
  | Array -> Json.String "array"
  | Atomic_loc -> Json.String "atomicLoc"
  | Bool -> Json.String "bool"
  | Box -> Json.String "box"
  | Bytes -> Json.String "bytes"
  | Char -> Json.String "char"
  | Continuation -> Json.String "continuation"
  | Eff -> Json.String "eff"
  | Eval -> Json.String "eval"
  | Exn -> Json.String "exn"
  | Expr -> Json.String "expr"
  | Extension_constructor -> Json.String "extensionConstructor"
  | Float -> Json.String "float"
  | Float16x16 -> Json.String "float16x16"
  | Float16x32 -> Json.String "float16x32"
  | Float16x8 -> Json.String "float16x8"
  | Float32 -> Json.String "float32"
  | Float32_u -> Json.String "float32U"
  | Float32x16 -> Json.String "float32x16"
  | Float32x4 -> Json.String "float32x4"
  | Float32x8 -> Json.String "float32x8"
  | Float64x2 -> Json.String "float64x2"
  | Float64x4 -> Json.String "float64x4"
  | Float64x8 -> Json.String "float64x8"
  | Floatarray -> Json.String "floatarray"
  | Iarray -> Json.String "iarray"
  | Idx_atomic -> Json.String "idxAtomic"
  | Idx_imm -> Json.String "idxImm"
  | Idx_mut -> Json.String "idxMut"
  | Int -> Json.String "int"
  | Int16 -> Json.String "int16"
  | Int16x16 -> Json.String "int16x16"
  | Int16x32 -> Json.String "int16x32"
  | Int16x8 -> Json.String "int16x8"
  | Int32 -> Json.String "int32"
  | Int32_u -> Json.String "int32U"
  | Int32x16 -> Json.String "int32x16"
  | Int32x4 -> Json.String "int32x4"
  | Int32x8 -> Json.String "int32x8"
  | Int64 -> Json.String "int64"
  | Int64_u -> Json.String "int64U"
  | Int64x2 -> Json.String "int64x2"
  | Int64x4 -> Json.String "int64x4"
  | Int64x8 -> Json.String "int64x8"
  | Int8 -> Json.String "int8"
  | Int8x16 -> Json.String "int8x16"
  | Int8x32 -> Json.String "int8x32"
  | Int8x64 -> Json.String "int8x64"
  | Lazy_t -> Json.String "lazyT"
  | Lexing_position -> Json.String "lexingPosition"
  | List -> Json.String "list"
  | Mask -> Json.String "mask"
  | Nativeint -> Json.String "nativeint"
  | Nativeint_u -> Json.String "nativeintU"
  | Option -> Json.String "option"
  | Or_null -> Json.String "orNull"
  | String -> Json.String "string"
  | Uint16_u -> Json.String "uint16U"
  | Uint32_u -> Json.String "uint32U"
  | Uint64_u -> Json.String "uint64U"
  | Uint8_u -> Json.String "uint8U"
  | Unativeint_u -> Json.String "unativeintU"
  | Unit -> Json.String "unit"

let rec module_path : Model.module_path -> Json.t = function
  | Apply { functor_; argument } ->
    Json.Object
      [ "functor", module_path functor_; "argument", module_path argument ]
    |> tag "apply"
  | Compilation_unit { name } ->
    global_module_name name
    |> tag "name"
    |> tag "compilationUnit"
  | In_context { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "inContext"
  | Submodule { within; index } ->
    Json.Object [ "within", module_path within; "index", Json.int index ]
    |> tag "submodule"

let rec expr : Model.Expr.t -> Json.t = function
  | Apply { func; arg } ->
    Json.Object
      [ "func", expr func
      ; "arg", expr arg
      ]
    |> tag "apply"
  | Arbitrary -> Json.String "arbitrary"
  | Assign { de_bruijn; value } ->
    Json.Object [ "deBruijn", Json.int de_bruijn; "value", expr value ]
    |> tag "assign"
  | Field { within; index } ->
    Json.Object
      [ "indexInto", expr within
      ; "index", Json.int index
      ]
    |> tag "field"
  | For { start; stop; direction; body } ->
    Json.Object
      [ ( "start"
        , expr start
        )
      ; ( "stop"
        , expr stop
        )
      ; ( "direction"
        , match direction with
          | Upto -> Json.String "upto"
          | Downto -> Json.String "downto"
        )
      ; ( "body"
        , expr body
        )
      ]
    |> tag "forLoop"
  | Function { parameter; body } ->
    Json.Object
      [ "parameter", expr_binder parameter
      ; "body", expr body
      ]
    |> tag "function"
  | In_context { ident = id } -> ident id |> tag "ident" |> tag "inContext"
  | Let_binding { bound; body } ->
    Json.Object
      [ "bound", expr_bound bound
      ; "body", expr body
      ]
    |> tag "letBinding"
  | Let_rec { bindings; body } ->
    Json.Object
      [ "bindings", array expr_bound bindings
      ; "body", expr body
      ]
    |> tag "letRec"
  | Mutable_let { bound; body } ->
    Json.Object
      [ "bound", expr_bound bound
      ; "body", expr body
      ]
    |> tag "mutableLet"
  | Mutable_var { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "mutableVar"
  | Predef_exception { name } ->
    string name |> tag "name" |> tag "predefException"
  | Primitive p -> primitive p |> tag "primitive" |> tag "primitive"
  | Static_catch { body; parameters; handler } ->
    Json.Object
      [ "body", expr body
      ; "parameters", array expr_binder parameters
      ; "handler", expr handler
      ]
    |> tag "staticCatch"
  | Static_raise { label; args } ->
    Json.Object [ "label", Json.int label; "args", array expr args ]
    |> tag "staticRaise"
  | Scalar_operation operation ->
    scalar_operation operation |> tag "operation" |> tag "scalarOperation"
  | Send { kind; method_; obj; args } ->
    Json.Object
      [ ( "kind"
        , match kind with
          | Self -> Json.String "self"
          | Public -> Json.String "public"
          | Cached -> Json.String "cached" )
      ; "method", expr method_
      ; "object", expr obj
      ; "args", array expr args
      ]
    |> tag "send"
  | String_switch { scrutinee; cases; default } ->
    Json.Object
      [ "scrutinee", expr scrutinee
      ; "cases", array string_switch_case cases
      ; "default", option expr default
      ]
    |> tag "stringSwitch"
  | Stuck -> Json.String "stuck"
  | Switch { scrutinee; n_consts; n_blocks; consts; blocks; failaction } ->
    Json.Object
      [ "scrutinee", expr scrutinee
      ; "nImmediates", Json.int n_consts
      ; "nBlocks", Json.int n_blocks
      ; "immediates", array immediate_switch_case consts
      ; "blocks", array block_switch_case blocks
      ; "failAction", option expr failaction
      ]
    |> tag "switch"
  | Value v ->
    value v |> tag "value" |> tag "val"
  | Try_with { body; handler } ->
    Json.Object [ "body", expr body; "handler", expr handler ]
    |> tag "tryWith"
  | Var { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "var"
  | While { condition; body } ->
    Json.Object [ "condition", expr condition; "body", expr body ]
    |> tag "whileLoop"

and value : Model.Value.t -> Json.t = function
  | Block indirection ->
    begin match indirection with
    | No_mutable_fields { block } ->
      begin match block with
      | { tag = i; contents } ->
        let contents =
          begin match contents with
          | Values { values } ->
            array value values
            |> tag "fields"
            |> tag "values"
          | Bytes { bytes } ->
            array Json.int bytes
            |> tag "data"
            |> tag "bytes"
          | Closure { body } -> expr body |> tag "body" |> tag "closure"
          | Custom { operations; payload } ->
            Json.Object
              [ ( "operations"
                , match operations with
                  | Boxed_int32 -> Json.String "boxedInt32"
                  | Boxed_int64 -> Json.String "boxedInt64"
                  | Boxed_nativeint -> Json.String "boxedNativeint" )
              ; "payload", Json.Number (Int64.to_string payload)
              ]
            |> tag "custom"
          end
        in
        Json.Object
          [ "tag", Json.int i
          ; "contents", contents
          ]
      end
      |> tag "block"
      |> tag "noMutableFields"
    end
    |> tag "indirection"
    |> tag "block"
  | Immediate { bits_above_lsb } ->
    Json.int bits_above_lsb
    |> tag "bitsAboveLsb"
    |> tag "imm"
    |> tag "immediate"
  | Null -> Json.String "null"

and expr_binder
    ({ name_or_anonymous; layout; type_or_unknown } : Model.Expr.binder)
    : Json.t =
  Json.Object
    [ "nameOrAnonymous", option string name_or_anonymous
    ; "layout", expr_layout layout
    ; "typeOrUnknown", option type_expr type_or_unknown
    ]

and expr_bound
    ({ binder; value } : Model.Expr.bound)
    : Json.t =
  Json.Object
    [ "binder", expr_binder binder
    ; "value", expr value
    ]

and string_switch_case
    ({ string; body_if_string_matched } : Model.Expr.string_switch_case)
    : Json.t =
  Json.Object [ "bytes", bytes string; "body", expr body_if_string_matched ]

and immediate_switch_case
    ({ case; body_if_matched } : Model.Expr.switch_case) : Json.t =
  Json.Object
    [ "immediate", Json.int case |> tag "bitsAboveLsb"
    ; "body", expr body_if_matched
    ]

and block_switch_case
    ({ case; body_if_matched } : Model.Expr.switch_case) : Json.t =
  Json.Object
    [ "tag", Json.int case
    ; "body", expr body_if_matched
    ]

and scalar_operation : Model.Expr.Scalar_operation.t -> Json.t = function
  | Cast { source; destination; arg } ->
    Json.Object
      [ "source", width source
      ; "destination", width destination
      ; "arg", expr arg
      ]
    |> tag "cast"
  | Unary { width; operation; arg } ->
    Json.Object
      [ "width", integral_width width
      ; "operation", unary_scalar_operation operation
      ; "arg", expr arg
      ]
    |> tag "unary"
  | Binary { width; operation; lhs; rhs } ->
    Json.Object
      [ "width", integral_width width
      ; "operation", binary_scalar_operation operation
      ; "lhs", expr lhs
      ; "rhs", expr rhs
      ]
    |> tag "binary"
  | Float_unary { width; operation; arg } ->
    Json.Object
      [ "width", float_width width
      ; "operation", float_unary operation
      ; "arg", expr arg
      ]
    |> tag "floatUnary"
  | Float_binary { width; operation; lhs; rhs } ->
    Json.Object
      [ "width", float_width width
      ; "operation", float_binary operation
      ; "lhs", expr lhs
      ; "rhs", expr rhs
      ]
    |> tag "floatBinary"

and width : Model.Expr.Scalar_operation.Width.t -> Json.t = function
  | Integral w -> integral_width w |> tag "width" |> tag "integral"
  | Floating w -> float_width w |> tag "width" |> tag "floating"

and float_width : Model.Expr.Scalar_operation.Float_width.t -> Json.t =
  function
  | Float32 -> Json.String "float32"
  | Float64 -> Json.String "float64"
  | Unboxed_float32 -> Json.String "unboxedFloat32"
  | Unboxed_float64 -> Json.String "unboxedFloat64"

and float_unary : Model.Expr.Scalar_operation.Float_unary.t -> Json.t =
  function
  | Abs -> Json.String "absolute"
  | Neg -> Json.String "negate"

and float_binary : Model.Expr.Scalar_operation.Float_binary.t -> Json.t =
  function
  | Arithmetic operation ->
    begin match operation with
    | Add -> Json.String "add"
    | Div -> Json.String "divide"
    | Mul -> Json.String "multiply"
    | Sub -> Json.String "subtract"
    end
    |> tag "arithmetic"
    |> tag "arithmetic"
  | Comparison comparison ->
    begin match comparison with
    | Eq -> Json.String "equal"
    | Ne -> Json.String "notEqual"
    | Lt -> Json.String "lessThan"
    | Not_lt -> Json.String "notLessThan"
    | Gt -> Json.String "greaterThan"
    | Not_gt -> Json.String "notGreaterThan"
    | Le -> Json.String "lessEqual"
    | Not_le -> Json.String "notLessEqual"
    | Ge -> Json.String "greaterEqual"
    | Not_ge -> Json.String "notGreaterEqual"
    end
    |> tag "comparison"
    |> tag "comparison"
  | Three_way_compare -> Json.String "threeWayCompare"

and integral_width : Model.Expr.Scalar_operation.Integral_width.t -> Json.t =
  function
  | Int -> Json.String "int"
  | Int8 -> Json.String "int8"
  | Int16 -> Json.String "int16"
  | Int32 -> Json.String "int32"
  | Int64 -> Json.String "int64"
  | Nativeint -> Json.String "nativeint"
  | Untagged_int -> Json.String "untaggedInt"
  | Untagged_int8 -> Json.String "untaggedInt8"
  | Untagged_int16 -> Json.String "untaggedInt16"
  | Unboxed_int32 -> Json.String "unboxedInt32"
  | Unboxed_int64 -> Json.String "unboxedInt64"
  | Unboxed_nativeint -> Json.String "unboxedNativeint"

and unary_scalar_operation : Model.Expr.Scalar_operation.Unary.t -> Json.t =
  function
  | Bswap -> Json.String "byteSwap"
  | Neg -> Json.String "negate"
  | Not -> Json.String "bitwiseNot"
  | Pred -> Json.String "predecessor"
  | Succ -> Json.String "successor"

and binary_scalar_operation
    : Model.Expr.Scalar_operation.Binary.t -> Json.t =
  function
  | Integral operation ->
    integral_binary_scalar_operation operation
    |> tag "integral"
    |> tag "integral"
  | Shift operation -> shift operation |> tag "shift" |> tag "shift"
  | Integer_comparison comparison ->
    integer_comparison comparison
    |> tag "integerComparison"
    |> tag "integerComparison"
  | Three_way_compare s ->
    signedness_json s |> tag "signedness" |> tag "threeWayCompare"

and signedness_json
    : Model.Expr.Scalar_operation.Binary.Integral.signedness -> Json.t =
  function
  | Signed -> Json.String "signed"
  | Unsigned -> Json.String "unsigned"

and integral_binary_scalar_operation
    : Model.Expr.Scalar_operation.Binary.Integral.t -> Json.t =
  let division
      (is_safe : Model.Expr.Scalar_operation.Binary.Integral.division_is_safe)
      (signedness : Model.Expr.Scalar_operation.Binary.Integral.signedness)
      : Json.t =
    Json.Object
      [ ( "isSafe"
        , match is_safe with
          | Safe -> Json.True
          | Unsafe -> Json.False )
      ; "signedness", signedness_json signedness
      ]
  in
  function
  | Add -> Json.String "add"
  | And -> Json.String "bitwiseAnd"
  | Div { is_safe; signedness } -> division is_safe signedness |> tag "divide"
  | Mod { is_safe; signedness } -> division is_safe signedness |> tag "modulo"
  | Mul -> Json.String "multiply"
  | Or -> Json.String "bitwiseOr"
  | Sub -> Json.String "subtract"
  | Xor -> Json.String "bitwiseXor"

and shift : Model.Expr.Scalar_operation.Binary.Shift.t -> Json.t = function
  | Asr -> Json.String "arithmeticShiftRight"
  | Lsl -> Json.String "logicalShiftLeft"
  | Lsr -> Json.String "logicalShiftRight"

and integer_comparison
    : Model.Expr.Scalar_operation.Binary.Integer_comparison.t -> Json.t =
  function
  | Eq -> Json.String "equal"
  | Ne -> Json.String "notEqual"
  | Lt -> Json.String "lessThan"
  | Gt -> Json.String "greaterThan"
  | Le -> Json.String "lessEqual"
  | Ge -> Json.String "greaterEqual"
  | Ult -> Json.String "unsignedLessThan"
  | Ugt -> Json.String "unsignedGreaterThan"
  | Ule -> Json.String "unsignedLessEqual"
  | Uge -> Json.String "unsignedGreaterEqual"

and primitive : Model.Expr.Primitive.t -> Json.t = function
  | Array_get { bounds_checked } ->
    bool bounds_checked |> tag "boundsChecked" |> tag "arrayGet"
  | Array_length -> Json.String "arrayLength"
  | Array_set { bounds_checked } ->
    bool bounds_checked |> tag "boundsChecked" |> tag "arraySet"
  | Atomic_add_field -> Json.String "atomicAddField"
  | Atomic_compare_exchange_field -> Json.String "atomicCompareExchangeField"
  | Atomic_compare_set_field -> Json.String "atomicCompareSetField"
  | Atomic_exchange_field -> Json.String "atomicExchangeField"
  | Atomic_fetch_add_field -> Json.String "atomicFetchAddField"
  | Atomic_land_field -> Json.String "atomicLandField"
  | Atomic_load_field -> Json.String "atomicLoadField"
  | Atomic_lor_field -> Json.String "atomicLorField"
  | Atomic_lxor_field -> Json.String "atomicLxorField"
  | Atomic_set_field -> Json.String "atomicSetField"
  | Atomic_sub_field -> Json.String "atomicSubField"
  | Bigarray_dim { dimension } ->
    Json.int dimension |> tag "dimension" |> tag "bigarrayDim"
  | Bigarray_get { bounds_checked; dimensions } ->
    Json.Object
      [ "boundsChecked", bool bounds_checked
      ; "dimensions", Json.int dimensions
      ]
    |> tag "bigarrayGet"
  | Bigarray_set { bounds_checked; dimensions } ->
    Json.Object
      [ "boundsChecked", bool bounds_checked
      ; "dimensions", Json.int dimensions
      ]
    |> tag "bigarraySet"
  | Bytes_get { bounds_checked } ->
    bool bounds_checked |> tag "boundsChecked" |> tag "bytesGet"
  | Bytes_length -> Json.String "bytesLength"
  | Bytes_set { bounds_checked } ->
    bool bounds_checked |> tag "boundsChecked" |> tag "bytesSet"
  | C_call { name } -> string name |> tag "name" |> tag "cCall"
  | Compile_time_constant { constant } ->
    begin match constant with
    | Big_endian -> Json.String "bigEndian"
    | Word_size -> Json.String "wordSize"
    | Int_size -> Json.String "intSize"
    | Max_wosize -> Json.String "maxWosize"
    | Ostype_unix -> Json.String "ostypeUnix"
    | Ostype_win32 -> Json.String "ostypeWin32"
    | Ostype_cygwin -> Json.String "ostypeCygwin"
    | Backend_type -> Json.String "backendType"
    | Arch_amd64 -> Json.String "archAmd64"
    | Arch_arm64 -> Json.String "archArm64"
    end
    |> tag "constant"
    |> tag "compileTimeConstant"
  | Continue -> Json.String "continue"
  | Cpu_relax -> Json.String "cpuRelax"
  | Discontinue -> Json.String "discontinue"
  | Discontinue_with_backtrace -> Json.String "discontinueWithBacktrace"
  | Dls_get -> Json.String "dlsGet"
  | Domain_index -> Json.String "domainIndex"
  | Duplicate_array { mutability = m } ->
    mutability m |> tag "mutability" |> tag "duplicateArray"
  | Float_field { index } -> Json.int index |> tag "index" |> tag "floatField"
  | Get_idx -> Json.String "getIdx"
  | Ignore -> Json.String "ignore"
  | Is_int -> Json.String "isInt"
  | Is_null -> Json.String "isNull"
  | Is_out -> Json.String "isOut"
  | Load { container; bits; signed; result; bounds_checked } ->
    Json.Object
      [ "container", load_store_container container
      ; "bits", Json.int bits
      ; "signed", bool signed
      ; "result", integral_width result
      ; "boundsChecked", bool bounds_checked
      ]
    |> tag "load"
  | Make_array { mutability = m } ->
    mutability m |> tag "mutability" |> tag "makeArray"
  | Make_block { mutability = m; n_fields; tag = t } ->
    Json.Object
      [ ( "mutability"
        , mutability m
        )
      ; ( "nFields"
        , Json.int n_fields
        )
      ; ( "tag"
        , Json.int t
        )
      ]
    |> tag "makeBlock"
  | Make_float_block { mutability = m } ->
    mutability m |> tag "mutability" |> tag "makeFloatBlock"
  | Make_lazy_block { tag = lazy_block_tag } ->
    begin match lazy_block_tag with
    | Lazy -> Json.String "lazy"
    | Forward -> Json.String "forward"
    end
    |> tag "tag"
    |> tag "makeLazyBlock"
  | Mutable_field { index } ->
    Json.int index |> tag "index" |> tag "mutableField"
  | Not -> Json.String "not"
  | Obj_dup -> Json.String "objDup"
  | Offset_ref { delta } -> Json.int delta |> tag "delta" |> tag "offsetRef"
  | Perform -> Json.String "perform"
  | Physical_equality -> Json.String "physicalEquality"
  | Poll -> Json.String "poll"
  | Raise -> Json.String "raise"
  | Reperform -> Json.String "reperform"
  | Set_field { index } -> Json.int index |> tag "index" |> tag "setField"
  | Set_field_computed -> Json.String "setFieldComputed"
  | Set_float_field { index } ->
    Json.int index |> tag "index" |> tag "setFloatField"
  | Set_idx -> Json.String "setIdx"
  | Store { container; bits; argument; bounds_checked } ->
    Json.Object
      [ "container", load_store_container container
      ; "bits", Json.int bits
      ; "argument", integral_width argument
      ; "boundsChecked", bool bounds_checked
      ]
    |> tag "store"
  | String_get { bounds_checked } ->
    bool bounds_checked |> tag "boundsChecked" |> tag "stringGet"
  | String_length -> Json.String "stringLength"
  | Thread_self_id -> Json.String "threadSelfId"
  | Tls_get -> Json.String "tlsGet"
  | Unbox_unit -> Json.String "unboxUnit"
  | With_stack -> Json.String "withStack"
  | With_stack_preemptible -> Json.String "withStackPreemptible"

and load_store_container
    : Model.Expr.Primitive.load_store_container -> Json.t = function
  | String -> Json.String "string"
  | Bytes -> Json.String "bytes"

and type_constr : Model.Type.constr -> Json.t = function
  | In_module { within; index } ->
    Json.Object [ "within", module_path within; "index", Json.int index ]
    |> tag "inModule"
  | Predef p -> predef p |> tag "predef" |> tag "predef"

and module_type : Model.Type.module_type -> Json.t = function
  | Signature { absent; present } ->
    Json.Object
      [ "absent", array (named module_item_absent_at_runtime) absent
      ; "present", array (named module_item_present_at_runtime) present
      ]
    |> tag "signature"
  | Functor { parameter; result } ->
    Json.Object
      [ "parameter", functor_parameter parameter
      ; "result", module_type result
      ]
    |> tag "functor"

and functor_parameter : Model.Type.functor_parameter -> Json.t = function
  | Generative -> Json.String "generative"
  | Applicative parameter ->
    module_type parameter |> tag "parameter" |> tag "applicative"

and type_decl ({ manifest; parameter_layouts } : Model.Type.decl) : Json.t =
  Json.Object
    [ "manifest", type_manifest manifest
    ; "params", array parameter_layout parameter_layouts
    ]

and type_manifest : Model.Type.manifest -> Json.t = function
  | Abstract { layout } ->
    parameter_layout layout |> tag "layout" |> tag "abstract"
  | Variant { layout; n_constants; block_fields } ->
    Json.Object
      [ "layout", parameter_layout layout
      ; "nConstants", Json.int n_constants
      ; "blockFields", array (array type_expr) block_fields
      ]
    |> tag "variant"
  | Manifest { definition } ->
    type_expr definition |> tag "definition" |> tag "manifest"

and law_flag : Asttypes.law_flag -> Json.t = function
  | Testable -> Json.String "testable"
  | Provable -> Json.String "provable"

and law
    ({ flag; type_parameter_layouts; params; assumptions; conclusion }
     : Model.Type.law_decl)
    : Json.t =
  Json.Object
    [ "flag", law_flag flag
    ; "typeParameterLayouts", array parameter_layout type_parameter_layouts
    ; "params", array type_expr params
    ; "assumptions", array law_clause assumptions
    ; "conclusion", law_clause conclusion
    ]

and law_clause ({ type_of_lhs_and_rhs; lhs; rhs } : Model.Type.law_clause)
    : Json.t =
  Json.Object
    [ "typeOfLhsAndRhs", type_expr type_of_lhs_and_rhs
    ; "lhs", expr lhs
    ; "rhs", expr rhs
    ]
  |> tag "comparesEqual"

and module_item_absent_at_runtime
    : Model.Type.module_item_absent_at_runtime -> Json.t = function
  | Type decl -> type_decl decl |> tag "decl" |> tag "typeDecl"
  | Law decl -> law decl |> tag "decl" |> tag "law"
  | Erased -> Json.String "erased"

and module_item_present_at_runtime
    : Model.Type.module_item_present_at_runtime -> Json.t = function
  | Type_extension -> Json.String "typeExtension"
  | Module m -> module_type m |> tag "moduleType" |> tag "mod"
  | Val v -> type_expr v |> tag "valType" |> tag "val"

and type_expr : Model.Type.t -> Json.t = function
  | Arrow { domain; codomain } ->
    Json.Object
      [ "domain", type_expr domain
      ; "codomain", type_expr codomain
      ]
    |> tag "arrow"
  | Constr { constr; args } ->
    Json.Object
      [ "constructor", type_constr constr
      ; "args", array type_expr args
      ]
    |> tag "constr"
  | First_class_module { signature } ->
    module_type signature |> tag "signature" |> tag "firstClassModule"
  | Object { method_names; method_types; rest } ->
    Json.Object
      [ "methodNames", array string method_names
      ; "methodTypes", array type_expr method_types
      ; "rest", option type_expr rest
      ]
    |> tag "object"
  | Poly { layout; body } ->
    Json.Object
      [ "layout", parameter_layout layout
      ; "body", type_expr body
      ]
    |> tag "poly"
  | Product { components } ->
    array type_expr components |> tag "components" |> tag "product"
  | Quote { body } -> type_expr body |> tag "body" |> tag "quote"
  | Type_var { de_bruijn } -> Json.int de_bruijn |> tag "deBruijn" |> tag "var"

let context : Model.Obligation.context -> Json.t = function
  | Enclosing_module { signature } ->
    module_type signature |> tag "signature" |> tag "enclosingModule"
  | Function_parameter { ident = id; type_ } ->
    Json.Object [ "ident", ident id; "type", option type_expr type_ ]
    |> tag "functionParameter"
  | Let_binding { ident = id; expr = e } ->
    Json.Object [ "ident", ident id; "expr", expr e ] |> tag "letBinding"
  | Then_branch { condition } ->
    expr condition |> tag "condition" |> tag "thenBranch"
  | Else_branch { condition } ->
    expr condition |> tag "condition" |> tag "elseBranch"

let unsafe : Model.Obligation.unsafe -> Json.t = function
  | Inhabits { expr = e; type_ } ->
    Json.Object [ "expr", expr e; "type", type_expr type_ ] |> tag "inhabits"
  | Law { decl } -> law decl |> tag "decl" |> tag "law"

let obligation
    ({ name; context = c; unsafe_operation } : Model.Obligation.t)
    : Json.t =
  Json.Object
    [ "name", string name
    ; "context", array context c
    ; "unsafeOperation", unsafe unsafe_operation
    ]

let intf = module_type

let impl = array obligation

let precondition : Model.Focus.precondition -> Json.t = function
  | Bind { ident = id; semantic_type; definition } ->
    Json.Object
      [ "ident", ident id
      ; "semanticType", type_expr semantic_type
      ; "definition", expr definition
      ]
    |> tag "bind"
  | Evaluated_to { expr = e; value = v } ->
    Json.Object [ "expr", expr e; "value", value v ]
    |> tag "evaluatedTo"

let rec focus : Model.Focus.t -> Json.t = function
  | Precondition { precondition = p; after } ->
    Json.Object [ "precondition", precondition p; "after", focus after ]
    |> tag "precondition"
  | Semantic_type_obligation { expr = e; semantic_type } ->
    Json.Object [ "expr", expr e; "semanticType", type_expr semantic_type ]
    |> tag "semanticTypeObligation"
  | Equal { semantic_type; lhs; rhs } ->
    Json.Object
      [ "semanticType", type_expr semantic_type
      ; "lhs", expr lhs
      ; "rhs", expr rhs
      ]
    |> tag "equal"

let focuses (items : Model.Focus.t Misc.Stdlib.String.Map.t) : Json.t =
  Json.Object
    (Misc.Stdlib.String.Map.bindings items
     |> List.map (fun (name, item) -> name, focus item))
