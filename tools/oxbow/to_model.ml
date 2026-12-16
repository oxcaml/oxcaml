module Module_indices = struct
  type t =
    { absent : Ident.t list
    ; present : Ident.t list
    }

  let push (item : Types.signature_item) ({ absent; present } : t) : t =
    let ident = Types.signature_item_id item in
    if Includemod.is_runtime_component item
    then { absent; present = ident :: present }
    else { absent = ident :: absent; present }

  let of_signature (signature : Types.signature) : t =
    List.fold_right push signature { absent = []; present = [] }

  let of_module_type (modtype : Types.module_type) : t =
    match modtype with
    | Mty_signature signature -> of_signature signature
    | _ ->
      raise
        (Error.Message
           (Format.asprintf
              "Module type to indices not yet implemented: %a"
              Printtyp.modtype modtype))

  let find_present (matches : Ident.t -> bool) ({ present; _ } : t)
      : int option =
    List.find_mapi
      (fun index ident -> if matches ident then Some index else None)
      present

  let find_absent (matches : Ident.t -> bool) ({ absent; _ } : t)
      : int option =
    List.find_mapi
      (fun index ident -> if matches ident then Some index else None)
      absent
end

module Type_context = struct
  type t =
    { env : Env.t
    ; scraped_types : Scraped_types.t
    ; modules : Module_indices.t list
    ; type_variables : Types.type_expr list
    }

  let bind_type_variable (variable : Types.type_expr) (t : t) : t =
    { t with type_variables = variable :: t.type_variables }

  let enter_signature (items : Types.signature) (t : t) : t =
    { t with
      env = Env.add_signature items t.env
    ; modules = Module_indices.of_signature items :: t.modules
    }

  let enter_functor_parameter
      (ident : Ident.t)
      (parameter : Types.module_type)
      (t : t)
      : t =
    { t with
      env = Env.add_module ident Mp_present parameter t.env
    ; modules = Module_indices.{ absent = []; present = [ ident ] } :: t.modules
    }
end

let predef : string -> Model.Type.predef = function
  | "addr" -> Addr
  | "addr_imm" -> Addr_imm
  | "array" -> Array
  | "atomic_loc" -> Atomic_loc
  | "bool" -> Bool
  | "box" -> Box
  | "bytes" -> Bytes
  | "char" -> Char
  | "continuation" -> Continuation
  | "eff" -> Eff
  | "eval" -> Eval
  | "exn" -> Exn
  | "expr" -> Expr
  | "extension_constructor" -> Extension_constructor
  | "float" -> Float
  | "float16x16" -> Float16x16
  | "float16x32" -> Float16x32
  | "float16x8" -> Float16x8
  | "float32" -> Float32
  | "float32_u" -> Float32_u
  | "float32x16" -> Float32x16
  | "float32x4" -> Float32x4
  | "float32x8" -> Float32x8
  | "float64x2" -> Float64x2
  | "float64x4" -> Float64x4
  | "float64x8" -> Float64x8
  | "floatarray" -> Floatarray
  | "iarray" -> Iarray
  | "idx_atomic" -> Idx_atomic
  | "idx_imm" -> Idx_imm
  | "idx_mut" -> Idx_mut
  | "int" -> Int
  | "int16" -> Int16
  | "int16x16" -> Int16x16
  | "int16x32" -> Int16x32
  | "int16x8" -> Int16x8
  | "int32" -> Int32
  | "int32_u" -> Int32_u
  | "int32x16" -> Int32x16
  | "int32x4" -> Int32x4
  | "int32x8" -> Int32x8
  | "int64" -> Int64
  | "int64_u" -> Int64_u
  | "int64x2" -> Int64x2
  | "int64x4" -> Int64x4
  | "int64x8" -> Int64x8
  | "int8" -> Int8
  | "int8x16" -> Int8x16
  | "int8x32" -> Int8x32
  | "int8x64" -> Int8x64
  | "lazy_t" -> Lazy_t
  | "lexing_position" -> Lexing_position
  | "list" -> List
  | "mask" -> Mask
  | "nativeint" -> Nativeint
  | "nativeint_u" -> Nativeint_u
  | "option" -> Option
  | "or_null" -> Or_null
  | "string" -> String
  | "uint16_u" -> Uint16_u
  | "uint32_u" -> Uint32_u
  | "uint64_u" -> Uint64_u
  | "uint8_u" -> Uint8_u
  | "unativeint_u" -> Unativeint_u
  | "unit" -> Unit
  | other ->
    raise
      (Error.Message
         (Format.sprintf "predef not yet implemented: %s" other))

type context =
  { variables : Ident.t list
  ; labels : Static_label.t list
  ; type_context : Type_context.t
  }

let bind_variables (idents : Ident.t list) (context : context) : context =
  { context with variables = List.rev_append idents context.variables }

let integral_width (integral : _ Scalar.Integral.t)
    : Model.Expr.Scalar_operation.Integral_width.t =
  match integral with
  | Value (Taggable Int) -> Int
  | Value (Taggable Int8) -> Int8
  | Value (Taggable Int16) -> Int16
  | Value (Boxable (Int32 _)) -> Int32
  | Value (Boxable (Int64 _)) -> Int64
  | Value (Boxable (Nativeint _)) -> Nativeint
  | Naked (Taggable Int) -> Untagged_int
  | Naked (Taggable Int8) -> Untagged_int8
  | Naked (Taggable Int16) -> Untagged_int16
  | Naked (Boxable (Int32 _)) -> Unboxed_int32
  | Naked (Boxable (Int64 _)) -> Unboxed_int64
  | Naked (Boxable (Nativeint _)) -> Unboxed_nativeint

let float_width (floating : _ Scalar.Floating.t)
    : Model.Expr.Scalar_operation.Float_width.t =
  match floating with
  | Value (Float32 _) -> Float32
  | Value (Float64 _) -> Float64
  | Naked (Float32 _) -> Unboxed_float32
  | Naked (Float64 _) -> Unboxed_float64

let scalar_width (scalar : _ Scalar.t) : Model.Expr.Scalar_operation.Width.t =
  match scalar with
  | Value (Integral width) -> Integral (integral_width (Value width))
  | Naked (Integral width) -> Integral (integral_width (Naked width))
  | Value (Floating width) -> Floating (float_width (Value width))
  | Naked (Floating width) -> Floating (float_width (Naked width))

let float_arithmetic
    : Scalar.Operation.Binary.Float_op.t ->
      Model.Expr.Scalar_operation.Float_binary.Arithmetic.t = function
  | Add -> Add
  | Sub -> Sub
  | Mul -> Mul
  | Div -> Div

let float_comparison
    : Scalar.Float_comparison.t ->
      Model.Expr.Scalar_operation.Float_binary.Comparison.t = function
  | CFeq -> Eq
  | CFneq -> Ne
  | CFlt -> Lt
  | CFnlt -> Not_lt
  | CFgt -> Gt
  | CFngt -> Not_gt
  | CFle -> Le
  | CFnle -> Not_le
  | CFge -> Ge
  | CFnge -> Not_ge

let float_unary
    : Scalar.Operation.Unary.Float_op.t ->
      Model.Expr.Scalar_operation.Float_unary.t = function
  | Neg -> Neg
  | Abs -> Abs

let division_is_safe
    : Scalar.Operation.Binary.Int_op.division_is_safe ->
      Model.Expr.Scalar_operation.Binary.Integral.division_is_safe = function
  | Safe -> Safe
  | Unsafe -> Unsafe

let signedness
    : Scalar.Signedness.t ->
      Model.Expr.Scalar_operation.Binary.Integral.signedness = function
  | Signed -> Signed
  | Unsigned -> Unsigned

let int_op
    : Scalar.Operation.Binary.Int_op.t ->
      Model.Expr.Scalar_operation.Binary.Integral.t = function
  | Add -> Add
  | And -> And
  | Div (is_safe, s) ->
    Div { is_safe = division_is_safe is_safe; signedness = signedness s }
  | Mod (is_safe, s) ->
    Mod { is_safe = division_is_safe is_safe; signedness = signedness s }
  | Mul -> Mul
  | Or -> Or
  | Sub -> Sub
  | Xor -> Xor

let shift_op
    : Scalar.Operation.Binary.Shift_op.t ->
      Model.Expr.Scalar_operation.Binary.Shift.t = function
  | Asr -> Asr
  | Lsl -> Lsl
  | Lsr -> Lsr

let integer_comparison
    : Scalar.Integer_comparison.t ->
      Model.Expr.Scalar_operation.Binary.Integer_comparison.t = function
  | Ceq -> Eq
  | Cne -> Ne
  | Clt -> Lt
  | Cgt -> Gt
  | Cle -> Le
  | Cge -> Ge
  | Cult -> Ult
  | Cugt -> Ugt
  | Cule -> Ule
  | Cuge -> Uge

let unary_int_op
    : Scalar.Operation.Unary.Int_op.t -> Model.Expr.Scalar_operation.Unary.t =
  function
  | Bswap -> Bswap
  | Neg -> Neg
  | Not -> Not
  | Pred -> Pred
  | Succ -> Succ

let binary_operation ~(lhs : Model.Expr.t) ~(rhs : Model.Expr.t)
    : _ Scalar.Operation.Binary.t -> Model.Expr.Scalar_operation.t =
  let integral width (operation : Model.Expr.Scalar_operation.Binary.t)
      : Model.Expr.Scalar_operation.t =
    Binary { width = integral_width width; operation; lhs; rhs }
  in
  let floating width (operation : Model.Expr.Scalar_operation.Float_binary.t)
      : Model.Expr.Scalar_operation.t =
    Float_binary { width = float_width width; operation; lhs; rhs }
  in
  function
  | Integral (width, op) -> integral width (Integral (int_op op))
  | Shift (width, op, _) -> integral width (Shift (shift_op op))
  | Icmp (width, comparison) ->
    integral width (Integer_comparison (integer_comparison comparison))
  | Three_way_compare_int (s, width) ->
    integral width (Three_way_compare (signedness s))
  | Floating (width, op) -> floating width (Arithmetic (float_arithmetic op))
  | Fcmp (width, comparison) ->
    floating width (Comparison (float_comparison comparison))
  | Three_way_compare_float width -> floating width Three_way_compare

let de_bruijn (context : context) (ident : Ident.t) : int =
  match List.find_index (Ident.same ident) context.variables with
  | Some i -> i
  | None ->
    raise
      (Error.Message
         (Format.asprintf "variable not in scope: %a" Ident.print ident))

let variable
    ?(if_not_found = fun ident -> Model.Expr.In_context { ident })
    (context : context)
    (ident : Ident.t)
    : Model.Expr.t =
  match List.find_index (Ident.same ident) context.variables with
  | Some de_bruijn -> Var { de_bruijn; ident }
  | None -> if_not_found ident

let nullability : Lambda.nullable -> Model.Layout.nullability = function
  | Nullable -> Nullable
  | Non_nullable -> Non_null

let boxed_float_bit_width
    : Primitive.boxed_float -> Model.Layout.bit_width_32_or_64 = function
  | Boxed_float32 -> Bit_width_32
  | Boxed_float64 -> Bit_width_64

let boxed_int_bit_width
    : Primitive.boxed_integer -> Model.Layout.bit_width_32_or_64_or_native =
  function
  | Boxed_int32 -> Platform_independent Bit_width_32
  | Boxed_int64 -> Platform_independent Bit_width_64
  | Boxed_nativeint -> Native_bit_width

let array_kind : Lambda.array_kind -> Model.Layout.array_kind = function
  | Paddrarray -> Non_floats
  | Pfloatarray -> Floats
  | Pgenarray -> General_values
  | Pintarray -> Immediates
  | other ->
    raise
      (Error.Message
         ("Array kind not yet implemented: " ^ Printlambda.array_kind other))

let rec value_kind ({ raw_kind; nullable } : Lambda.value_kind)
    : Model.Layout.value_kind =
  { non_null = non_null_value_kind raw_kind
  ; nullability = nullability nullable
  }

and block_constructor_kind (tag : int)
    : Lambda.constructor_shape -> Model.Layout.block_constructor_kind = function
  | Constructor_shape_undetermined -> { tag; shape = Undetermined }
  | Constructor_shape_uniform value_kinds ->
    { tag; shape = Uniform (List.map value_kind value_kinds) }
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Block constructor shape not yet implemented: %a"
            (Printlambda.tag_and_constructor_shape Printlambda.value_kind)
              (tag, other)))

and non_null_value_kind
    : Lambda.value_kind_non_null ->
      Model.Layout.non_null_value_kind = function
  | Parrayval ak -> Array (array_kind ak)
  | Pboxedfloatval bit_width ->
    Boxed_float { bit_width = boxed_float_bit_width bit_width }
  | Pboxedintval bit_width ->
    Boxed_int { bit_width = boxed_int_bit_width bit_width }
  | Pgenval -> General_value
  | Pintval -> Immediate
  | Pvariant { consts; non_consts } ->
    Variant
      { immediates =
          List.map
            (fun bits_above_lsb -> Model.Value.{ bits_above_lsb })
            consts
      ; blocks =
          List.map
            (fun (tag, c) -> block_constructor_kind tag c)
            non_consts
      }
  | raw_kind ->
    raise
      (Error.Message
         (Format.asprintf
            "Non-null value kind not yet implemented: %a"
            Printlambda.value_kind
              Lambda.{ raw_kind; nullable = Non_nullable }))

let lambda_layout : Lambda.layout -> Model.Layout.t = function
  | Pvalue vk -> Value { value_kind = value_kind vk }
  | Pvoid -> Void
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Layout not yet implemented: %a"
            Printlambda.layout other))

let jkind_of_type_parameter (t : Types.type_expr) : Types.jkind_lr =
  begin match Types.get_desc t with
  | Tvar { jkind; _ }
  | Tunivar { jkind; _ }
    -> jkind
  | _ ->
    raise
      (Error.Message
         (Format.asprintf
            "type parameter without jkind not yet supported: %a"
            Printtyp.type_expr t))
  end

let layout_of_jkind ~env (jkind : Types.jkind_l) (t : Types.type_expr)
    : Model.Layout.parameter =
  match Jkind.sort_option_of_jkind env jkind with
  | Some sort ->
    let sort = Jkind.Sort.default_for_transl_and_get sort in
    Fixed_layout (Typeopt.layout env Location.none sort t |> lambda_layout)
  | None -> Layout_polymorphic

let layout_of_type_parameter ~env (t : Types.type_expr) : Model.Layout.parameter =
  layout_of_jkind ~env (jkind_of_type_parameter t |> Jkind.disallow_right) t

let compilation_unit unit_ : Model.Expr.t =
  let ident = Ident.create_global (Compilation_unit.to_global_name_exn unit_) in
  In_context { ident }

let rec expr_address (context : context)
    : Env.address -> Model.Expr.t = function
  | Aunit (cu, _) -> compilation_unit cu
  | Adot (prefix, _, index) ->
    Field { within = expr_address context prefix; index }
  | Alocal ident -> variable context ident

let local_module ~(type_context : Type_context.t) (ident : Ident.t)
    : Model.module_path =
  let find (de_bruijn : int) (module_indices : Module_indices.t) =
    Module_indices.find_present (Ident.same ident) module_indices
    |> Option.map (fun index ->
         Model.Submodule { within = In_context { de_bruijn }; index })
  in
  match List.find_mapi find type_context.modules with
  | Some submodule -> submodule
  | None ->
    raise
      (Error.Message
         (Format.asprintf "module not in scope: %a" Ident.print ident))

let rec module_path
    ~(type_context : Type_context.t)
    (path : Path.t)
    : Model.module_path =
  match Env.normalize_module_path None type_context.env path with
  | Pident ident when Ident.is_global ident ->
    Compilation_unit { name = Ident.to_global_exn ident }
  | Pident ident -> local_module ~type_context ident
  | Pdot (prefix, name) as path ->
    let Types.{ md_type; _ } = Env.find_module prefix type_context.env in
    let named ident = String.equal (Ident.name ident) name in
    let module_indices =
      Mtype.scrape_alias type_context.env md_type
      |> Module_indices.of_module_type
    in
    begin match Module_indices.find_present named module_indices with
    | Some index ->
      Submodule { within = module_path ~type_context prefix; index }
    | None ->
      raise
        (Error.Message
           (Format.asprintf "module not in scope: %a"
              (Format_doc.compat Path.print) path))
    end
  | Papply (functor_, argument) ->
    Apply
      { functor_ = module_path ~type_context functor_
      ; argument = module_path ~type_context argument
      }
  | Pextra_ty _ as path ->
    raise
      (Error.Message
         (Format.asprintf "module path not yet supported: %a"
            (Format_doc.compat Path.print) path))

let spec_constant : Spec.constant -> Model.Value.t = function
  | Const_int bits_above_lsb -> Immediate { bits_above_lsb }

let variant_definition
    ident
    (decl : Types.type_declaration)
    layout
    ~field_type =
  let constructor (_, (c : Data_types.constructor_description)) =
    match c with
    | { cstr_generalized = false; cstr_inlined = None; cstr_args = [];
        cstr_constant = true; _ } -> Some (Either.Left ())
    | { cstr_generalized = false; cstr_inlined = None; cstr_constant = false;
        cstr_shape = (Constructor_uniform_value | Constructor_undetermined);
        cstr_args; _ } ->
      Some (Either.Right cstr_args)
    | _ -> None
  in
  match decl.type_private, decl.type_kind with
  | Public, Type_variant (_, Variant_boxed _, _) ->
    Datarepr.constructors_of_type ~current_unit:None (Pident ident) decl
    |> Misc.Stdlib.List.map_option constructor
    |> Option.map (fun constructors ->
      let constants, blocks = List.partition_map Fun.id constructors in
      let field (arg : Types.constructor_argument) = field_type arg.ca_type in
      Model.Type.Variant
        { layout
        ; n_constants = List.length constants
        ; block_fields = List.map (List.map field) blocks
        })
  | _ -> None

type law_source =
  | Implementation of Typedtree.law_declaration
  | Signature of Types.law_declaration

let rec lambda (context : context)
    : Lambda.lambda -> Model.Expr.t =
  begin function
  | Lapply { ap_func; ap_args; _ } ->
    let fold (func : Model.Expr.t) (arg : Lambda.lambda) : Model.Expr.t =
      Apply { func; arg = lambda context arg }
    in
    List.fold_left fold (lambda context ap_func) ap_args
  | Lassign (ident, value) ->
    Assign
      { de_bruijn = de_bruijn context ident; value = lambda context value }
  | Lconst (c : Lambda.structured_constant) ->
    Value (structured_constant c)
  | Levent (body, _) | Lexclave body ->
    (* CR wsturgeon: why? *)
    lambda context body
  | Lfor { for_id; for_from; for_to; for_dir; for_body; _ } ->
    For
      { start = lambda context for_from
      ; stop = lambda context for_to
      ; direction =
          begin match for_dir with
          | Upto -> Upto
          | Downto -> Downto
          end
      ; body = lambda (bind_variables [for_id] context) for_body
      }
  | Lfunction lf -> lfunction context lf
  | Lifthenelse (cond, body_if_true, body_if_false, layout) ->
    let equivalent_switch_statement : Lambda.lambda =
      let cases : Lambda.lambda_switch =
        { sw_numconsts = 2
        ; sw_consts = [ 0, body_if_false ]
        ; sw_numblocks = 0
        ; sw_blocks = []
        ; sw_failaction = Some body_if_true
        }
      in
      Lswitch (cond, cases, Debuginfo.Scoped_location.Loc_unknown, layout)
    in
    lambda context equivalent_switch_statement
  | Llaw (ident, body) ->
    begin match
      Scraped_types.find_law
        context.type_context.scraped_types
        ident
    with
    | Some decl ->
      let decl = law context (Implementation decl) in
      Law { decl; ident; body = lambda context body }
    | None -> raise (Error.Message ("missing law: " ^ Ident.name ident))
    end
  | Llet (_, layout, ident, uid, bound, body) ->
    Let_binding
      { bound =
          { binder =
              { ident
              ; layout = lambda_layout layout
              ; type_or_unknown = binder_type context ident uid
              }
          ; value = lambda context bound
          }
      ; body = lambda (bind_variables [ident] context) body
      }
  | Lletrec (bindings, body) ->
    let context =
      bind_variables
        (List.map (fun ({ id; _ } : Lambda.rec_binding) -> id) bindings)
        context
    in
    let binding ({ debug_uid; def; id } : Lambda.rec_binding) : Model.Expr.bound =
      { binder =
        { layout = lambda_layout Lambda.layout_function
        ; ident = id
        ; type_or_unknown = binder_type context id debug_uid
        }
      ; value = Lambda.Lfunction def |> lambda context
      }
    in
    Let_rec
      { bindings = List.map binding bindings
      ; body = lambda context body
      }
  | Lmutlet (layout, ident, uid, bound, body) ->
    Mutable_let
      { bound =
          { binder =
              { ident
              ; layout = lambda_layout layout
              ; type_or_unknown = binder_type context ident uid
              }
          ; value = lambda context bound
          }
      ; body = lambda (bind_variables [ident] context) body
      }
  | Lmutvar ident -> Mutable_var { de_bruijn = de_bruijn context ident }
  | Lprim (p, args, _) -> primitive context args p
  | Lsafe (Assumed, _) -> Stuck
  | Lsafe (Proven ty, body) ->
    Prove_me_safe
      { expr = lambda context body
      ; syntactic_type =
          Ctype.free_variables ty
          |> poly ~type_context:context.type_context ty
      }
  | Lsend (kind, method_, obj, args, _, _, _, _, _) ->
    Send
      { kind =
          begin match kind with
          | Self -> Self
          | Public -> Public
          | Cached -> Cached
          end
      ; method_ = lambda context method_
      ; obj = lambda context obj
      ; args = List.map (lambda context) args
      }
  | Lregion (body, _) -> lambda context body
  | Lsequence (first, second) ->
    let ident = Ident.create_local "_" in
    Let_binding
      { bound =
          { binder = { ident; layout = Top; type_or_unknown = None }
          ; value = lambda context first
          }
      ; body = lambda (bind_variables [ident] context) second
      }
  | Lstaticcatch (body, (label, params), handler, _, _) ->
    Static_catch
      { body =
          lambda
            { context with labels = label :: context.labels }
            body
      ; handler =
          lambda
            (bind_variables (List.map (fun (id, _, _) -> id) params) context)
            handler
      ; parameters =
          let binder_of_param (ident, _, layout) : Model.Expr.binder =
            { ident
            ; layout = lambda_layout layout
            ; type_or_unknown = None
            }
          in
          List.map binder_of_param params
      }
  | Lstaticraise (label, args) ->
    begin match List.find_index (Static_label.equal label) context.labels with
    | Some label ->
      Static_raise { label; args = List.map (lambda context) args }
    | None ->
      raise
        (Error.Message
           (Format.asprintf "static label not in scope: %a"
              Static_label.format label))
    end
  | Lstringswitch (scrutinee, cases, default, _, _) ->
    String_switch
      { scrutinee = lambda context scrutinee
      ; cases =
          List.map
            (fun (string, body) : Model.Expr.string_switch_case ->
              { string; body_if_string_matched = lambda context body })
            cases
      ; default = Option.map (lambda context) default
      }
  | Lswitch (scrutinee, cases, _, _) ->
    Switch
      { scrutinee = lambda context scrutinee
      ; cases =
          List.map
            (switch_immediate context)
            cases.sw_consts @
          List.map
            (switch_block_tag context)
            cases.sw_blocks
      ; failaction = Option.map (lambda context) cases.sw_failaction
      }
  | Ltrywith (body, ident, _, handler, _) ->
    Try_with
      { body = lambda context body
      ; exn =
          { ident
          ; layout = lambda_layout Lambda.layout_exception
          ; type_or_unknown =
              Some (Model.Type.Constr { constr = Predef Exn; args = [] })
          }
      ; handler = lambda (bind_variables [ident] context) handler
      }
  | Lvar ident -> variable context ident
  | Lwhile { wh_cond; wh_body } ->
    While
      { condition = lambda context wh_cond; body = lambda context wh_body }
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Lambda constructor not yet implemented: %a"
            Printlambda.lambda other))
  end

and lfunction (context : context) : Lambda.lfunction -> Model.Expr.t = function
  | { kind = Curried _; body; params; _ } ->
    lfunction_destructured context body params
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Function declaration not yet implemented: %a"
            Printlambda.lfunction other))

and lfunction_destructured
    (context : context)
    (body : Lambda.lambda)
    : Lambda.lparam list -> Model.Expr.t = function
  | [] -> lambda context body
  | { name = ident; layout; debug_uid; _ } :: params ->
    Function
      { parameter =
          { ident
          ; layout = lambda_layout layout
          ; type_or_unknown = binder_type context ident debug_uid
          }
      ; body =
          lfunction_destructured (bind_variables [ident] context) body params
      }

and structured_constant : Lambda.structured_constant -> Model.Value.t =
  begin function
  | Const_base c -> constant c
  | Const_null -> Null
  | Const_immstring s -> bytes_block ~tag:Obj.string_tag s
  | Const_float_block floats ->
    let bits = Bytes.create (8 * List.length floats) in
    List.iteri
      (fun i f ->
         Bytes.set_int64_le bits (8 * i) (Int64.bits_of_float (float_of_string f)))
      floats;
    bytes_block ~tag:Obj.double_array_tag (Bytes.to_string bits)
  | Const_block (tag, fields) ->
    let values = List.map structured_constant fields in
    Block
      (No_mutable_fields { block = { tag; contents = Values { values } } })
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Structured constant not yet implemented: %a"
            Printlambda.structured_constant other))
  end

and custom (operations : Model.Value.custom_operations) (payload : int64)
    : Model.Value.t =
  Block
    (No_mutable_fields
       { block =
           { tag = Obj.custom_tag
           ; contents = Custom { operations; payload } } })

and bytes_block ~(tag : int) (s : string) : Model.Value.t =
  let bytes = List.map Char.code (List.of_seq (String.to_seq s)) in
  Block (No_mutable_fields { block = { tag; contents = Bytes { bytes } } })

and constant : Typedtree.constant -> Model.Value.t =
  begin function
  | Const_int bits_above_lsb -> Immediate { bits_above_lsb }
  | Const_char c -> Immediate { bits_above_lsb = Char.code c }
  | Const_int32 payload -> custom Boxed_int32 (Int64.of_int32 payload)
  | Const_int64 payload -> custom Boxed_int64 payload
  | Const_nativeint payload ->
    custom Boxed_nativeint (Targetint.to_int64 payload)
  | Const_string (s, _, _) -> bytes_block ~tag:Obj.string_tag s
  | Const_float f ->
    let bits = Bytes.create 8 in
    Bytes.set_int64_le bits 0 (Int64.bits_of_float (float_of_string f));
    bytes_block ~tag:Obj.double_tag (Bytes.to_string bits)
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Constant not yet implemented: %a"
            Printlambda.structured_constant
              (Const_base other : Lambda.structured_constant)))
  end

and primitive (context : context) (args : Lambda.lambda list)
    : Lambda.primitive -> Model.Expr.t =
  let primitive (primitive : Model.Expr.Primitive.t) : Model.Expr.t =
    let fold (func : Model.Expr.t) (arg : Lambda.lambda) : Model.Expr.t =
      Apply { func; arg = lambda context arg }
    in
    List.fold_left fold (Model.Expr.Primitive primitive) args
  in
  let tagged_int tagged : Model.Expr.Scalar_operation.Integral_width.t =
    if tagged then Int else Untagged_int
  in
  let boxed_int32 boxed : Model.Expr.Scalar_operation.Integral_width.t =
    if boxed then Int32 else Unboxed_int32
  in
  let boxed_int64 boxed : Model.Expr.Scalar_operation.Integral_width.t =
    if boxed then Int64 else Unboxed_int64
  in
  let load container ~bits ~signed ~result ~unsafe =
    primitive
      (Load { container; bits; signed; result; bounds_checked = not unsafe })
  in
  let store container ~bits ~argument ~unsafe =
    primitive
      (Store { container; bits; argument; bounds_checked = not unsafe })
  in
  begin function
  | Pfield (index, _, Reads_agree) ->
    begin match args with
    | [arg] -> Field { within = lambda context arg; index }
    | [] | _ :: _ :: _ ->
      raise
        (Error.Message
           "Field access given multiple arguments")
    end
  | Pfield (index, _, Reads_vary) -> primitive (Mutable_field { index })
  | Pget_idx _ -> primitive Get_idx
  | Pignore -> primitive Ignore
  | Pisint _ -> primitive Is_int
  | Pisout -> primitive Is_out
  | Pgetpredef ident -> Predef_exception { name = Ident.name ident }
  | Pgetglobal (cu, _) -> compilation_unit cu
  | Pmakeblock (tag, mutability, _, _) ->
    Make_block
      { mutability =
          begin match mutability with
          | Immutable | Immutable_unique -> Immutable
          | Mutable -> Mutable
          end
      ; n_fields = List.length args
      ; tag
      }
    |> primitive
  | Pmixedfield (path, _, Reads_agree) ->
    begin match args with
    | [arg] ->
      List.fold_left
        (fun within index : Model.Expr.t -> Field { within; index })
        (lambda context arg)
        path
    | [] | _ :: _ :: _ ->
      raise
        (Error.Message
           "Mixed field access given multiple arguments")
    end
  | Parrayrefs _ -> primitive (Array_get { bounds_checked = true })
  | Parrayrefu _ -> primitive (Array_get { bounds_checked = false })
  | Parraylength _ -> primitive Array_length
  | Parraysets _ -> primitive (Array_set { bounds_checked = true })
  | Parraysetu _ -> primitive (Array_set { bounds_checked = false })
  | Patomic_add_field -> primitive Atomic_add_field
  | Patomic_compare_exchange_field _ ->
    primitive Atomic_compare_exchange_field
  | Patomic_compare_set_field _ -> primitive Atomic_compare_set_field
  | Patomic_exchange_field _ -> primitive Atomic_exchange_field
  | Patomic_fetch_add_field -> primitive Atomic_fetch_add_field
  | Patomic_land_field -> primitive Atomic_land_field
  | Patomic_load_field _ -> primitive Atomic_load_field
  | Patomic_lor_field -> primitive Atomic_lor_field
  | Patomic_lxor_field -> primitive Atomic_lxor_field
  | Patomic_set_field _ -> primitive Atomic_set_field
  | Patomic_sub_field -> primitive Atomic_sub_field
  | Pbytesrefs -> primitive (Bytes_get { bounds_checked = true })
  | Pbytesrefu -> primitive (Bytes_get { bounds_checked = false })
  | Pbyteslength -> primitive Bytes_length
  | Pbytessets -> primitive (Bytes_set { bounds_checked = true })
  | Pbytessetu -> primitive (Bytes_set { bounds_checked = false })
  | Pccall { prim_name; _ } -> primitive (C_call { name = prim_name })
  | Pctconst constant ->
    primitive
      (Compile_time_constant
         { constant =
             begin match constant with
             | Big_endian -> Big_endian
             | Word_size -> Word_size
             | Int_size -> Int_size
             | Max_wosize -> Max_wosize
             | Ostype_unix -> Ostype_unix
             | Ostype_win32 -> Ostype_win32
             | Ostype_cygwin -> Ostype_cygwin
             | Backend_type -> Backend_type
             | Standard_library_default ->
               raise (Error.Message "Unsupported %standard_library_default")
             | Arch_amd64 -> Arch_amd64
             | Arch_arm64 -> Arch_arm64
             end
         })
  | Pmakearray (_, Immutable, _) ->
    primitive (Make_array { mutability = Immutable })
  | Pmakearray (_, Mutable, _) ->
    primitive (Make_array { mutability = Mutable })
  | Pmakelazyblock Lazy_tag -> primitive (Make_lazy_block { tag = Lazy })
  | Pmakelazyblock Forward_tag ->
    primitive (Make_lazy_block { tag = Forward })
  | Pnot -> primitive Not
  | Pbigarraydim dimension -> primitive (Bigarray_dim { dimension })
  | Pbigarrayref (unsafe, dimensions, Pbigarray_unknown, Pbigarray_unknown_layout)
    ->
    primitive (Bigarray_get { bounds_checked = not unsafe; dimensions })
  | Pbigarrayset (unsafe, dimensions, Pbigarray_unknown, Pbigarray_unknown_layout)
    ->
    primitive (Bigarray_set { bounds_checked = not unsafe; dimensions })
  | Pcpu_relax -> primitive Cpu_relax
  | Pdls_get -> primitive Dls_get
  | Ptls_get -> primitive Tls_get
  | Pdomain_index -> primitive Domain_index
  | Pthread_self_id -> primitive Thread_self_id
  | Ppoll -> primitive Poll
  | Pobj_dup -> primitive Obj_dup
  | Pobj_magic _ -> primitive Obj_magic
  | Pwith_stack -> primitive With_stack
  | Pwith_stack_preemptible -> primitive With_stack_preemptible
  | Pperform -> primitive Perform
  | Preperform -> primitive Reperform
  | Pcontinue -> primitive Continue
  | Pdiscontinue -> primitive Discontinue
  | Pdiscontinue_with_backtrace -> primitive Discontinue_with_backtrace
  | Pfloatfield (index, _, _) -> primitive (Float_field { index })
  | Pisnull -> primitive Is_null
  | Psetfloatfield (index, _) -> primitive (Set_float_field { index })
  | Punbox_unit -> primitive Unbox_unit
  | Pduparray (_, Immutable) ->
    primitive (Duplicate_array { mutability = Immutable })
  | Pduparray (_, Mutable) ->
    primitive (Duplicate_array { mutability = Mutable })
  | Pmakefloatblock (Immutable, _) ->
    primitive (Make_float_block { mutability = Immutable })
  | Pmakefloatblock (Mutable, _) ->
    primitive (Make_float_block { mutability = Mutable })
  | Poffsetref delta -> primitive (Offset_ref { delta })
  | Pstring_load_i8 { unsafe; index_kind = Ptagged_int_index; tagged } ->
    load String ~bits:8 ~signed:true ~result:(tagged_int tagged) ~unsafe
  | Pstring_load_i16 { unsafe; index_kind = Ptagged_int_index; tagged } ->
    load String ~bits:16 ~signed:true ~result:(tagged_int tagged) ~unsafe
  | Pstring_load_16 { unsafe; index_kind = Ptagged_int_index } ->
    load String ~bits:16 ~signed:false ~result:Int ~unsafe
  | Pstring_load_32 { unsafe; index_kind = Ptagged_int_index; boxed; _ } ->
    load String ~bits:32 ~signed:true ~result:(boxed_int32 boxed) ~unsafe
  | Pstring_load_64 { unsafe; index_kind = Ptagged_int_index; boxed; _ } ->
    load String ~bits:64 ~signed:true ~result:(boxed_int64 boxed) ~unsafe
  | Pbytes_load_i8 { unsafe; index_kind = Ptagged_int_index; tagged } ->
    load Bytes ~bits:8 ~signed:true ~result:(tagged_int tagged) ~unsafe
  | Pbytes_load_i16 { unsafe; index_kind = Ptagged_int_index; tagged } ->
    load Bytes ~bits:16 ~signed:true ~result:(tagged_int tagged) ~unsafe
  | Pbytes_load_16 { unsafe; index_kind = Ptagged_int_index } ->
    load Bytes ~bits:16 ~signed:false ~result:Int ~unsafe
  | Pbytes_load_32 { unsafe; index_kind = Ptagged_int_index; boxed; _ } ->
    load Bytes ~bits:32 ~signed:true ~result:(boxed_int32 boxed) ~unsafe
  | Pbytes_load_64 { unsafe; index_kind = Ptagged_int_index; boxed; _ } ->
    load Bytes ~bits:64 ~signed:true ~result:(boxed_int64 boxed) ~unsafe
  | Pbytes_set_8 { unsafe; index_kind = Ptagged_int_index; tagged } ->
    store Bytes ~bits:8 ~argument:(tagged_int tagged) ~unsafe
  | Pbytes_set_16 { unsafe; index_kind = Ptagged_int_index; tagged } ->
    store Bytes ~bits:16 ~argument:(tagged_int tagged) ~unsafe
  | Pbytes_set_32 { unsafe; index_kind = Ptagged_int_index; boxed } ->
    store Bytes ~bits:32 ~argument:(boxed_int32 boxed) ~unsafe
  | Pbytes_set_64 { unsafe; index_kind = Ptagged_int_index; boxed } ->
    store Bytes ~bits:64 ~argument:(boxed_int64 boxed) ~unsafe
  | Parray_to_iarray | Parray_of_iarray
  | Popaque _ | Pbytes_to_string | Pbytes_of_string ->
    begin match args with
    | [arg] -> lambda context arg
    | [] | _ :: _ :: _ ->
      raise (Error.Message "Identity primitive given multiple arguments")
    end
  | Pphys_equal Eq -> primitive Physical_equality
  | Pphys_equal Noteq ->
    primitive Physical_equality
    |> fun arg -> Model.Expr.Apply { func = Primitive Not; arg }
  | Praise (Raise_regular | Raise_reraise | Raise_notrace) -> primitive Raise
  | Psequand ->
    begin match args with
    | [lhs; rhs] ->
      lambda context
        (Lambda.Lifthenelse
           (lhs, rhs, Lconst (Const_base (Const_int 0)), Lambda.layout_int))
    | [] | [_] | _ :: _ :: _ :: _ ->
      raise (Error.Message "`&&` requires exactly two arguments")
    end
  | Psequor ->
    begin match args with
    | [lhs; rhs] ->
      lambda context
        (Lambda.Lifthenelse
           (lhs, Lconst (Const_base (Const_int 1)), rhs, Lambda.layout_int))
    | [] | [_] | _ :: _ :: _ :: _ ->
      raise (Error.Message "`||` requires exactly two arguments")
    end
  | Psetfield (index, _, _) -> primitive (Set_field { index })
  | Psetfield_computed _ -> primitive Set_field_computed
  | Pscalar operation -> scalar_operation context args operation
  | Pset_idx _ -> primitive Set_idx
  | Pstringlength -> primitive String_length
  | Pstringrefs -> primitive (String_get { bounds_checked = true })
  | Pstringrefu -> primitive (String_get { bounds_checked = false })
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Primitive not yet implemented: %a"
            Printlambda.primitive other))
  end

and scalar_operation (context : context) (args : Lambda.lambda list)
    : _ Scalar.Operation.t -> Model.Expr.t = function
  | Binary operation ->
    begin match args with
    | [lhs; rhs] ->
      Scalar_operation
        (binary_operation operation
           ~lhs:(lambda context lhs)
           ~rhs:(lambda context rhs))
    | [] | [_] | _ :: _ :: _ :: _ ->
      raise
        (Error.Message
           "Binary scalar operation requires exactly two arguments")
    end
  | Unary (Integral (integral, operation)) ->
    begin match args with
    | [arg] ->
      Scalar_operation
        (Unary
           { width = integral_width integral
           ; operation = unary_int_op operation
           ; arg = lambda context arg
           })
    | [] | _ :: _ :: _ ->
      raise
        (Error.Message "Unary scalar operation requires exactly one argument")
    end
  | Unary (Static_cast { src; dst }) ->
    begin match args with
    | [arg] ->
      Scalar_operation
        (Cast
           { source = scalar_width src
           ; destination = scalar_width dst
           ; arg = lambda context arg
           })
    | [] | _ :: _ :: _ ->
      raise
        (Error.Message "Unary scalar operation requires exactly one argument")
    end
  | Unary (Floating (floating, operation)) ->
    begin match args with
    | [arg] ->
      Scalar_operation
        (Float_unary
           { width = float_width floating
           ; operation = float_unary operation
           ; arg = lambda context arg
           })
    | [] | _ :: _ :: _ ->
      raise
        (Error.Message "Unary scalar operation requires exactly one argument")
    end

and switch_immediate
    (context : context)
    ((bits_above_lsb, body_if_matched) : (int * Lambda.lambda))
    : Model.Expr.switch_case =
  { pattern = Immediate { bits_above_lsb }
  ; body_if_matched = lambda context body_if_matched
  }

and switch_block_tag
    (context : context)
    ((tag, body_if_matched) : (int * Lambda.lambda))
    : Model.Expr.switch_case =
  { pattern = Block_tag tag
  ; body_if_matched = lambda context body_if_matched
  }

and expr_path ~(env : Env.t) (context : context) (path : Path.t) : Model.Expr.t =
  let Types.{ val_kind; val_type; _ } =
    Env.find_value path env
    |> Subst.Lazy.force_value_description
  in
  match val_kind with
  | Val_reg _ ->
    Env.find_value_address ~loc:Location.none path env |> expr_address context
  | Val_prim prim ->
    Translprim.transl_primitive Loc_unknown prim env val_type
      ~poly_mode:(Some Mode.Locality.(disallow_right legacy))
      ~poly_sort:None
      ~yielding:Mode.Yielding.(disallow_right legacy)
      ~zero_alloc_check:None
      (Some path)
    |> lambda context
  | _ ->
    raise
      (Error.Message
         (Format.asprintf
            "value kind not yet implemented: %a"
            (Format_doc.compat Path.print) path))

and spec_expr ~(env : Env.t) (context : context)
    : Spec.expression -> Model.Expr.t = function
  | Sexp_var ident -> variable context ident
  | Sexp_constant c -> Value (spec_constant c)
  | Sexp_apply (func, args) ->
    List.fold_left
      (fun func (_, arg, _) ->
         Model.Expr.Apply { func; arg = spec_expr ~env context arg })
      (spec_expr ~env context func)
      args
  | Sexp_global (Pident ident as path) ->
    variable ~if_not_found:(fun _ -> expr_path ~env context path) context ident
  | Sexp_global path -> expr_path ~env context path

and type_expr
    ~(type_context : Type_context.t)
    (t : Types.type_expr)
    : Model.Type.t =
  let t = Ctype.expand_head type_context.env t in
  match Types.get_desc t with
  | Tarrow (_, domain, codomain, _) ->
    Arrow
      { domain = type_expr ~type_context domain
      ; codomain = type_expr ~type_context codomain
      }
  | Tconstr (path, args, _) ->
    Constr
      { constr = type_constr ~type_context path
      ; args = List.map (type_expr ~type_context) args
      }
  | Tpackage package ->
    First_class_module
      { signature =
          Typemod.modtype_of_package type_context.env Location.none package
          |> module_type ~type_context
      }
  | Tpoly (body, variables) ->
    poly ~type_context body variables
  | Ttuple components ->
    Product
      { components =
          List.map
            (fun (_, t) -> type_expr ~type_context t)
            components
      }
  | Tobject (fields, _) ->
    let fields, rest = Ctype.flatten_fields fields in
    let methods =
      List.filter_map
        (fun (name, kind, t) ->
           match Types.field_kind_repr kind with
           | Fpublic -> Some (name, type_expr ~type_context t)
           | Fprivate | Fabsent -> None)
        fields
    in
    Object
      { method_names = List.map fst methods
      ; method_types = List.map snd methods
      ; rest =
          begin match Types.get_desc rest with
          | Tnil -> None
          | _ -> Some (type_expr ~type_context rest)
          end
      }
  | Tquote body ->
    Quote { body = type_expr ~type_context body }
  | Tvar _ ->
    begin match
      List.find_index (Types.eq_type t) type_context.type_variables
    with
    | Some de_bruijn -> Type_var { de_bruijn }
    | None ->
      raise
        (Error.Message
           (Format.asprintf
              "type variable not in scope: %a"
              Printtyp.type_expr t))
    end
  | _ ->
    raise
      (Error.Message
         (Format.asprintf
            "Type expression not yet implemented: %a"
            Printtyp.type_expr t))

and type_constr
    ~(type_context : Type_context.t)
    : Path.t -> Model.Type.constr = function
  | Pident ident when Ident.is_predef ident ->
    Predef (predef (Ident.name ident))
  | Pident ident ->
    let find (de_bruijn : int) (module_indices : Module_indices.t) =
      Module_indices.find_absent (Ident.same ident) module_indices
      |> Option.map (fun index ->
           Model.Type.In_module
             { within = In_context { de_bruijn }; index })
    in
    begin match List.find_mapi find type_context.modules with
    | Some submodule -> submodule
    | None ->
      raise
        (Error.Message
           (Format.asprintf "type constructor not in scope: %a"
              Ident.print ident))
    end
  | (Pdot (prefix, name) as qualified) ->
    let Types.{ md_type; _ } = Env.find_module prefix type_context.env in
    let module_indices =
      Mtype.scrape_alias type_context.env md_type
      |> Module_indices.of_module_type
    in
    let named ident = String.equal (Ident.name ident) name in
    begin match Module_indices.find_absent named module_indices with
    | Some index ->
      In_module
        { within = module_path ~type_context prefix; index }
    | None ->
      raise
        (Error.Message
           (Format.asprintf
              "type constructor not in scope: %a"
              (Format_doc.compat Path.print) qualified))
    end
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "type constructor not yet supported: %a"
            (Format_doc.compat Path.print) other))

and poly
    ~(type_context : Type_context.t)
    (body : Types.type_expr)
    : Types.type_expr list -> Model.Type.t = function
  | [] -> type_expr ~type_context body
  | var :: variables ->
    Poly
      { layout = layout_of_type_parameter ~env:type_context.env var
      ; body =
          poly
            ~type_context:(Type_context.bind_type_variable var type_context)
            body
            variables
      }

and type_decl
    ~(type_context : Type_context.t)
    (ident : Ident.t)
    (decl : Types.type_declaration)
    : Model.Type.decl =
  let type_context = { type_context with type_variables = decl.type_params } in
  let field_type = type_expr ~type_context in
  let definition : Model.Type.definition =
    match decl.type_private, decl.type_manifest with
    | Public, Some definition -> Manifest { definition = field_type definition }
    | Public, None | Private, _ ->
      let t = Ctype.newconstr (Pident ident) decl.type_params in
      let layout = layout_of_jkind ~env:type_context.env decl.type_jkind t in
      begin match variant_definition ident decl layout ~field_type with
      | Some variant -> variant
      | None -> Abstract { layout }
      end
  in
  { definition
  ; parameter_layouts =
      List.map (layout_of_type_parameter ~env:type_context.env) decl.type_params
  }

and module_type
    ~(type_context : Type_context.t)
    (modtype : Types.module_type)
    : Model.Type.module_type =
  match Mtype.scrape_alias type_context.env modtype with
  | Mty_signature items ->
    Signature (signature ~type_context items)
  | Mty_functor (parameter, result, _, _) ->
    begin match parameter with
    | Named (Some ident, parameter, _) ->
      let parameter = Mtype.scrape type_context.env parameter in
      Functor
        { parameter = Applicative (module_type ~type_context parameter)
        ; result =
            module_type
              ~type_context:
                (Type_context.enter_functor_parameter
                   ident
                   parameter
                   type_context)
              result
        }
    | Unit ->
      Functor
        { parameter = Generative
        ; result = module_type ~type_context result
        }
    | Named (None, _, _) ->
      raise (Error.Message "Anonymous functor parameters are not yet supported")
    end
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Module type not yet implemented: %a"
            Printtyp.modtype other))

and signature
    ~(type_context : Type_context.t)
    (items : Types.signature)
    : Model.Type.signature =
  List.fold_right
    (signature_item
       ~type_context:(Type_context.enter_signature items type_context))
    items
    Model.Type.{ absent = []; present = [] }

and signature_item
    ~(type_context : Type_context.t)
    (item : Types.signature_item)
    ({ absent; present } : Model.Type.signature)
    : Model.Type.signature =
  let kind = signature_item_kind item in
  let name = Ident.name (Types.signature_item_id item) in
  if Includemod.is_runtime_component item
  then
    let item =
      signature_item_present_at_runtime ~type_context item
    in
    { absent; present = { kind; name; item } :: present }
  else
    let item = signature_item_absent_at_runtime ~type_context item in
    { absent = { kind; name; item } :: absent; present }

and signature_item_kind : Types.signature_item -> Model.Kind.t = function
  | Sig_value _ -> Val
  | Sig_type _ -> Type
  | Sig_typext _ -> Extension_constructor
  | Sig_module _ -> Module
  | Sig_modtype _ -> Module_type
  | Sig_law _ -> Law
  | (Sig_class _ | Sig_class_type _ | Sig_jkind _) as other ->
    raise
      (Error.Message
         (Format.asprintf
            "module item kind not yet implemented: %a"
            Printtyp.signature [other]))

and signature_item_absent_at_runtime
    ~(type_context : Type_context.t)
    : Types.signature_item -> Model.Type.module_item_absent_at_runtime = function
  | Sig_law (_, decl, _) ->
    begin match decl.law_flag with
    | Testable -> Erased
    | Provable ->
      let fields_of_enclosing_modules =
        List.fold_right
          (fun Module_indices.{ present; _ } -> bind_variables present)
          type_context.modules
          { variables = []; labels = []; type_context }
      in
      Law (law fields_of_enclosing_modules (Signature decl))
    end
  | Sig_type (ident, decl, _, _) -> Type (type_decl ~type_context ident decl)
  | Sig_modtype _
  | Sig_module _
  | Sig_value _
    -> Erased
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "module item absent at runtime not yet implemented: %a"
            Printtyp.signature [other]))

and signature_item_present_at_runtime
    ~(type_context : Type_context.t)
    : Types.signature_item -> Model.Type.module_item_present_at_runtime = function
  | Sig_value (_, { val_type; _ }, _) ->
    let free_variables = Ctype.free_variables val_type in
    Val
      (poly
         ~type_context:{ type_context with type_variables = [] }
         val_type
         free_variables)
  | Sig_module (_, _, { md_type }, _, _, _) ->
    Module (module_type ~type_context md_type)
  | Sig_typext _ -> Type_extension
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "module item present at runtime not yet implemented: %a"
            Printtyp.signature [other]))

and law
    (context : context)
    (source : law_source)
    : Model.Type.law_decl =
  let { Types.law_flag; law_params; _ } =
    match source with
    | Implementation decl -> decl.law_law
    | Signature decl -> decl
  in
  let law_param_ids, law_param_types = List.split law_params in
  let context = bind_variables law_param_ids context in
  let type_context =
    { context.type_context with
      type_variables = Ctype.free_variables_list law_param_types
    }
  in
  let clauses translate assumptions conclusion =
    let clause condition : Model.Type.equality =
      { lhs = translate condition
      ; rhs = lambda context (Lambda.of_bool true)
      ; syntactic_type = type_expr ~type_context Predef.type_bool
      }
    in
    List.map clause assumptions, clause conclusion
  in
  let preconditions, conclusion =
    match source with
    | Implementation decl ->
      let translate condition =
        Translspec.typedtree condition
        |> Translcore.transl_exp ~scopes:Debuginfo.Scoped_location.empty_scopes
             Lambda.layout_bool
        |> lambda context
      in
      clauses translate decl.law_assumptions decl.law_conclusion
    | Signature decl ->
      clauses (spec_expr ~env:type_context.env context)
        decl.law_assumptions decl.law_conclusion
  in
  { flag = law_flag
  ; type_parameter_layouts =
      List.map
        (layout_of_type_parameter ~env:type_context.env)
        type_context.type_variables
  ; parameters =
      List.map
        (fun (ident, ty) ->
           Model.Type.{ ident; syntactic_type = type_expr ~type_context ty })
        law_params
  ; preconditions
  ; conclusion
  }

and binder_type (context : context) ident uid : Model.Type.t option =
  match Scraped_types.find context.type_context.scraped_types ident uid with
  | None -> None
  | Some t ->
    match
      poly ~type_context:context.type_context t (Ctype.free_variables t)
    with
    | converted -> Some converted
    | exception Not_found -> None

let type_context scraped_types : Type_context.t =
  { env = Scraped_types.env scraped_types
  ; scraped_types
  ; modules = []
  ; type_variables = []
  }

type implementation =
  { expr : Model.Expr.t
  ; signature : Model.Type.signature
  ; dependencies : (Ident.t * Model.Type.signature) list
  }

let implementation ~scraped_types ~dependencies tlambda : implementation =
  let type_context = type_context scraped_types in
  let items = Scraped_types.signature scraped_types in
  let expr =
    let type_context =
      { type_context with modules = [ Module_indices.of_signature items ] }
    in
    lambda { variables = []; labels = []; type_context } tlambda
  in
  let dependencies =
    List.map
      (fun (ident, items) -> ident, signature ~type_context items)
      dependencies
  in
  { expr; signature = signature ~type_context items; dependencies }
