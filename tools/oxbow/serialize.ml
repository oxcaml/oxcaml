(* Serialize a Lean constructor to JSON by tagging its constructor name. *)
let tag (lean_ctor_name : string) (contents : Json.t) : Json.t =
  Json.Object [(lean_ctor_name, contents)]

let string (s : string) : Json.t = Json.String s

let array (f : 'a -> Json.t) (l : 'a list) : Json.t =
  Json.Array (List.map f l)

let option (f : 'a -> Json.t) : 'a option -> Json.t = function
  | None -> Json.Null
  | Some a -> f a

let global_module_name (name : Global_module.Name.t) : Json.t =
  name |> Global_module.Name.to_string |> string

let rec impl : Model.Expr.t -> Json.t = function
  | Apply { func; arg } ->
    Json.Object
      [ "func", impl func
      ; "arg", impl arg
      ]
    |> tag "apply"
  | Block { tag = i; mutability; fields } ->
    let mutability =
      match mutability with
      | Immutable -> Json.String "immutable"
      | Mutable -> Json.String "mutable"
    in
    Json.Object
      [ "tag", Json.int i
      ; "mutability", mutability
      ; "fields", array impl fields
      ]
    |> tag "block"
  | Field { within; index } ->
    Json.Object
      [ "indexInto", impl within
      ; "index", Json.int index
      ]
    |> tag "field"
  | Function { body } -> impl body |> tag "body" |> tag "function"
  | Let_binding { bound; body } ->
    Json.Object [ "bound", impl bound; "body", impl body ] |> tag "letBinding"
  | Let_rec { bindings; body } ->
    Json.Object [ "bindings", array impl bindings; "body", impl body ]
    |> tag "letRec"
  | Primitive { primitive = p; args } ->
    Json.Object [ "primitive", primitive p; "args", array impl args ]
    |> tag "primitive"
  | Static_catch { body; n_params; handler } ->
    Json.Object
      [ "body", impl body
      ; "nParams", Json.int n_params
      ; "handler", impl handler
      ]
    |> tag "staticCatch"
  | Static_raise { label; args } ->
    Json.Object [ "label", Json.int label; "args", array impl args ]
    |> tag "staticRaise"
  | Scalar_operation { operation } ->
    scalar_operation operation |> tag "operation" |> tag "scalarOperation"
  | Switch { scrutinee; n_consts; n_blocks; consts; blocks; failaction } ->
    Json.Object
      [ "scrutinee", impl scrutinee
      ; "nImmediates", Json.int n_consts
      ; "nBlocks", Json.int n_blocks
      ; "immediates", array immediate_switch_case consts
      ; "blocks", array block_switch_case blocks
      ; "failAction", option impl failaction
      ]
    |> tag "switch"
  | Compilation_unit { name } ->
    global_module_name name
    |> tag "name"
    |> tag "compilationUnit"
  | Value { value = v } ->
    value v |> tag "value" |> tag "val"
  | Var { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "var"

and value : Model.Value.t -> Json.t = function
  | Immediate { bits_above_lsb } ->
    Json.int bits_above_lsb
    |> tag "bitsAboveLsb"
    |> tag "imm"
    |> tag "immediate"
  | Indirection { indirection } ->
    begin match indirection with
    | Immutable { block } ->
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
          | Closure { body } -> impl body |> tag "body" |> tag "closure"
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

and immediate_switch_case
    ({ case; body_if_matched } : Model.Expr.switch_case) : Json.t =
  Json.Object
    [ "immediate", Json.int case |> tag "bitsAboveLsb"
    ; "body", impl body_if_matched
    ]

and block_switch_case
    ({ case; body_if_matched } : Model.Expr.switch_case) : Json.t =
  Json.Object
    [ "tag", Json.int case
    ; "body", impl body_if_matched
    ]

and scalar_operation : Model.Expr.Scalar_operation.t -> Json.t = function
  | Binary { operation; lhs; rhs } ->
    Json.Object
      [ "operation", binary_scalar_operation operation
      ; "lhs", impl lhs
      ; "rhs", impl rhs
      ]
    |> tag "binary"

and binary_scalar_operation
    : Model.Expr.Scalar_operation.Binary.t -> Json.t =
  function
  | Integral operation ->
    integral_binary_scalar_operation operation
    |> tag "integral"
    |> tag "integral"
  | Shift Asr ->
    Json.String "arithmeticShiftRight" |> tag "shift" |> tag "shift"
  | Integer_comparison comparison ->
    integer_comparison comparison
    |> tag "integerComparison"
    |> tag "integerComparison"

and integral_binary_scalar_operation
    : Model.Expr.Scalar_operation.Binary.Integral.t -> Json.t =
  function
  | Add -> Json.String "add"
  | Mod -> Json.String "modulo"
  | Sub -> Json.String "subtract"

and integer_comparison
    : Model.Expr.Scalar_operation.Binary.Integer_comparison.t -> Json.t =
  function
  | Ne -> Json.String "notEqual"
  | Lt -> Json.String "lessThan"
  | Gt -> Json.String "greaterThan"
  | Le -> Json.String "lessEqual"

and primitive : Model.Expr.Primitive.t -> Json.t = function
  | C_call { name } -> string name |> tag "name" |> tag "cCall"
  | Not -> Json.String "not"
  | Physical_equality -> Json.String "physicalEquality"
  | Raise -> Json.String "raise"
  | Sequential_and -> Json.String "sequentialAnd"
  | Sequential_or -> Json.String "sequentialOr"
  | Set_field_computed -> Json.String "setFieldComputed"

let predef : Model.predef -> Json.t = function
  | Array -> Json.String "array"
  | Bool -> Json.String "bool"
  | Bytes -> Json.String "bytes"
  | Char -> Json.String "char"
  | Exn -> Json.String "exn"
  | Float -> Json.String "float"
  | Int -> Json.String "int"
  | Int32 -> Json.String "int32"
  | List -> Json.String "list"
  | Option -> Json.String "option"
  | Or_null -> Json.String "or_null"
  | String -> Json.String "string"
  | Unit -> Json.String "unit"

let module_statics_field (within : Json.t) (index : int) : Json.t =
  Json.Object [ "within", within; "index", Json.int index ] |> tag "field"

let rec module_statics : Model.module_statics -> Json.t = function
  | Compilation_unit { name } ->
    global_module_name name
    |> tag "name"
    |> tag "compilationUnit"
  | Module_var { de_bruijn } ->
    Json.int de_bruijn |> tag "deBruijn" |> tag "var"
  | Module_field { within; index } ->
    module_statics_field (module_statics within) index

let type_constr : Model.type_constr -> Json.t = function
  | Type_constr_field { within; index } ->
    module_statics_field (module_statics within) index
  | Predef p -> predef p |> tag "predef" |> tag "predef"

let rec module_type ({ absent; present } : Model.module_type) : Json.t =
  Json.Object
    [ "absent", array type_decl absent
    ; "present", array module_item_present_at_runtime present
    ]

and type_decl ({ manifest; arity } : Model.type_decl) : Json.t =
  Json.Object
    [ "manifest", option val_type manifest
    ; "arity", Json.int arity
    ]

and module_item_present_at_runtime
    : Model.module_item_present_at_runtime -> Json.t = function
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
