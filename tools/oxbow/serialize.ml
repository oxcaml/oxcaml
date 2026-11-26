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

let bytes (s : string) : Json.t =
  array (fun c -> Json.int (Char.code c)) (List.of_seq (String.to_seq s))

let global_module_name (name : Global_module.Name.t) : Json.t =
  name |> Global_module.Name.to_string |> string

let mutability : Model.Expr.mutability -> Json.t = function
  | Immutable -> Json.String "immutable"
  | Mutable -> Json.String "mutable"

let rec expr : Model.Expr.t -> Json.t = function
  | Apply { func; arg } ->
    Json.Object
      [ "func", expr func
      ; "arg", expr arg
      ]
    |> tag "apply"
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
      [ "start", expr start
      ; "stop", expr stop
      ; ( "direction"
        , match direction with
          | Upto -> Json.String "upto"
          | Downto -> Json.String "downto" )
      ; "body", expr body
      ]
    |> tag "forLoop"
  | Function { body } -> expr body |> tag "body" |> tag "function"
  | Let_binding { bound; body } ->
    Json.Object [ "bound", expr bound; "body", expr body ] |> tag "letBinding"
  | Let_rec { bindings; body } ->
    Json.Object [ "bindings", array expr bindings; "body", expr body ]
    |> tag "letRec"
  | Mutable_let { bound; body } ->
    Json.Object [ "bound", expr bound; "body", expr body ] |> tag "mutableLet"
  | Mutable_var { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "mutableVar"
  | Predef_exception { name } ->
    string name |> tag "name" |> tag "predefException"
  | Primitive p -> primitive p |> tag "primitive" |> tag "primitive"
  | Static_catch { body; n_params; handler } ->
    Json.Object
      [ "body", expr body
      ; "nParams", Json.int n_params
      ; "handler", expr handler
      ]
    |> tag "staticCatch"
  | Static_raise { label; args } ->
    Json.Object [ "label", Json.int label; "args", array expr args ]
    |> tag "staticRaise"
  | Scalar_operation operation ->
    scalar_operation operation |> tag "operation" |> tag "scalarOperation"
  | String_switch { scrutinee; cases; default } ->
    Json.Object
      [ "scrutinee", expr scrutinee
      ; "cases", array string_switch_case cases
      ; "default", option expr default
      ]
    |> tag "stringSwitch"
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
  | Compilation_unit { name } ->
    global_module_name name
    |> tag "name"
    |> tag "compilationUnit"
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
  | Immediate { bits_above_lsb } ->
    Json.int bits_above_lsb
    |> tag "bitsAboveLsb"
    |> tag "imm"
    |> tag "immediate"
  | Indirection indirection ->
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
    |> tag "ptr"
    |> tag "indirection"

and string_switch_case
    ({ string; body } : Model.Expr.string_switch_case) : Json.t =
  Json.Object [ "bytes", bytes string; "body", expr body ]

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
      [ "source", integral_width source
      ; "destination", integral_width destination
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
  | Get_idx -> Json.String "getIdx"
  | Ignore -> Json.String "ignore"
  | Is_int -> Json.String "isInt"
  | Is_out -> Json.String "isOut"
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
  | Physical_equality -> Json.String "physicalEquality"
  | Raise -> Json.String "raise"
  | Set_field { index } -> Json.int index |> tag "index" |> tag "setField"
  | Set_field_computed -> Json.String "setFieldComputed"
  | Set_idx -> Json.String "setIdx"
  | String_get { bounds_checked } ->
    bool bounds_checked |> tag "boundsChecked" |> tag "stringGet"
  | String_length -> Json.String "stringLength"

let predef : Model.predef -> Json.t = function
  | Array -> Json.String "array"
  | Atomic_loc -> Json.String "atomicLoc"
  | Bool -> Json.String "bool"
  | Bytes -> Json.String "bytes"
  | Char -> Json.String "char"
  | Exn -> Json.String "exn"
  | Extension_constructor -> Json.String "extensionConstructor"
  | Float -> Json.String "float"
  | Int -> Json.String "int"
  | Int32 -> Json.String "int32"
  | Int64 -> Json.String "int64"
  | Lazy_t -> Json.String "lazyT"
  | List -> Json.String "list"
  | Nativeint -> Json.String "nativeint"
  | Option -> Json.String "option"
  | Or_null -> Json.String "orNull"
  | String -> Json.String "string"
  | Unit -> Json.String "unit"

let rec module_path : Model.module_path -> Json.t = function
  | Compilation_unit { name } ->
    global_module_name name
    |> tag "name"
    |> tag "compilationUnit"
  | In_context { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "inContext"
  | Submodule { within; index } ->
    Json.Object [ "within", module_path within; "index", Json.int index ]
    |> tag "submodule"

let type_constr : Model.type_constr -> Json.t = function
  | In_module { within; index } ->
    Json.Object [ "within", module_path within; "index", Json.int index ]
    |> tag "inModule"
  | Predef p -> predef p |> tag "predef" |> tag "predef"

let rec module_type : Model.module_type -> Json.t = function
  | Signature { absent; present } ->
    Json.Object
      [ "absent", array module_item_absent_at_runtime absent
      ; "present", array module_item_present_at_runtime present
      ]
    |> tag "signature"
  | Functor { parameter; result } ->
    Json.Object
      [ "parameter", functor_parameter parameter
      ; "result", module_type result
      ]
    |> tag "functor"

and functor_parameter : Model.functor_parameter -> Json.t = function
  | Generative -> Json.String "generative"
  | Applicative parameter ->
    module_type parameter |> tag "parameter" |> tag "applicative"

and type_decl ({ manifest; arity } : Model.type_decl) : Json.t =
  Json.Object
    [ "manifest", option val_type manifest
    ; "arity", Json.int arity
    ]

and law ({ params; assumptions; conclusion } : Model.law_decl) : Json.t =
  Json.Object
    [ "params", array val_type params
    ; "assumptions", array expr assumptions
    ; "conclusion", expr conclusion
    ]

and module_item_absent_at_runtime
    : Model.module_item_absent_at_runtime -> Json.t = function
  | Type decl -> type_decl decl |> tag "decl" |> tag "typeDecl"
  | Law decl -> law decl |> tag "decl" |> tag "law"
  | Erased -> Json.String "erased"

and module_item_present_at_runtime
    : Model.module_item_present_at_runtime -> Json.t = function
  | Type_extension -> Json.String "typeExtension"
  | Module m -> module_type m |> tag "moduleType" |> tag "mod"
  | Val v -> val_type v |> tag "valType" |> tag "val"

and val_type : Model.val_type -> Json.t = function
  | Arrow { domain; codomain } ->
    Json.Object
      [ "domain", val_type domain
      ; "codomain", val_type codomain
      ]
    |> tag "arrow"
  | Constr { constr; args } ->
    Json.Object
      [ "constructor", type_constr constr
      ; "args", array val_type args
      ]
    |> tag "constr"
  | First_class_module { signature } ->
    module_type signature |> tag "signature" |> tag "firstClassModule"
  | Poly { body } -> val_type body |> tag "body" |> tag "poly"
  | Product { components } ->
    array val_type components |> tag "components" |> tag "product"
  | Type_var { de_bruijn } -> Json.int de_bruijn |> tag "deBruijn" |> tag "var"

let intf = module_type
let impl = expr
