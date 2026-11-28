type context =
  { variables : Ident.t list
  ; labels : Static_label.t list
  }

let bind_variables (ids : Ident.t list) (context : context) : context =
  { context with variables = List.rev_append ids context.variables }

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

let scalar_integral_width (scalar : _ Scalar.t)
    : Model.Expr.Scalar_operation.Integral_width.t =
  match scalar with
  | Value (Integral width) -> integral_width (Value width)
  | Naked (Integral width) -> integral_width (Naked width)
  | other ->
    raise
      (Error.Message
         ("Scalar type not yet implemented: "
          ^ Scalar.to_string (Scalar.ignore_locality other)))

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

let binary_operation
    : _ Scalar.Operation.Binary.t ->
      Model.Expr.Scalar_operation.Integral_width.t
      * Model.Expr.Scalar_operation.Binary.t =
  function
  | Integral (integral, op) -> integral_width integral, Integral (int_op op)
  | Shift (integral, op, _) -> integral_width integral, Shift (shift_op op)
  | Icmp (integral, comparison) ->
    ( integral_width integral
    , Integer_comparison (integer_comparison comparison) )
  | Three_way_compare_int (s, integral) ->
    integral_width integral, Three_way_compare (signedness s)
  | other ->
    let other =
      Scalar.Operation.Binary.map other ~f:(fun _ -> Scalar.Any_locality_mode)
    in
    raise
      (Error.Message
         ("Binary scalar operation not yet implemented: "
          ^ Scalar.Operation.to_string (Binary other)))

let de_bruijn (context : context) (id : Ident.t) : int =
  match List.find_index (Ident.same id) context.variables with
  | Some de_bruijn -> de_bruijn
  | None ->
    raise
      (Error.Message
         (Format.asprintf "variable not in scope: %a" Ident.print id))

let rec lambda (context : context)
    : Lambda.lambda -> Model.Expr.t =
  begin function
  | Lapply { ap_func; ap_args; _ } ->
    let fold (func : Model.Expr.t) (arg : Lambda.lambda) : Model.Expr.t =
      Apply { func; arg = lambda context arg }
    in
    List.fold_left fold (lambda context ap_func) ap_args
  | Lassign (id, value) ->
    Assign
      { de_bruijn = de_bruijn context id; value = lambda context value }
  | Lconst (c : Lambda.structured_constant) ->
    Value (structured_constant c)
  | Levent (body, _) | Lexclave body ->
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
  | Lfunction ({ kind = Curried _; body; params; _ } : Lambda.lfunction) ->
    lfunction context body params
  | Lifthenelse (cond, body_if_true, body_if_false, layout) ->
    let equivalent_switch_statement : Lambda.lambda =
      let cases : Lambda.lambda_switch =
        { sw_numconsts = 2
        ; sw_consts = [ 0, body_if_false; 1, body_if_true ]
        ; sw_numblocks = 0
        ; sw_blocks = []
        ; sw_failaction = None
        }
      in
      Lswitch (cond, cases, Debuginfo.Scoped_location.Loc_unknown, layout)
    in
    lambda context equivalent_switch_statement
  | Llet (_, _, id, _, bound, body) ->
    Let_binding
      { bound = lambda context bound
      ; body = lambda (bind_variables [id] context) body
      }
  | Lletrec (bindings, body) ->
    let context =
      bind_variables
        (List.map (fun ({ id; _ } : Lambda.rec_binding) -> id) bindings)
        context
    in
    let binding ({ def; _ } : Lambda.rec_binding) =
      lambda context (Lfunction def : Lambda.lambda)
    in
    Let_rec
      { bindings = List.map binding bindings
      ; body = lambda context body
      }
  | Lmutlet (_, id, _, bound, body) ->
    Mutable_let
      { bound = lambda context bound
      ; body = lambda (bind_variables [id] context) body
      }
  | Lmutvar id -> Mutable_var { de_bruijn = de_bruijn context id }
  | Lprim (p, args, _) -> primitive context args p
  | Lregion (body, _) -> lambda context body
  | Lsequence (first, second) ->
    Let_binding
      { bound = lambda context first
      ; body =
          lambda (bind_variables [Ident.create_local "_"] context) second
      }
  | Lstaticcatch (body, (label, params), handler, _, _) ->
    Static_catch
      { body =
          lambda
            { context with labels = label :: context.labels }
            body
      ; n_params = List.length params
      ; handler =
          lambda
            (bind_variables (List.map (fun (id, _, _) -> id) params) context)
            handler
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
              { string; body = lambda context body })
            cases
      ; default = Option.map (lambda context) default
      }
  | Lswitch (scrutinee, cases, _, _) ->
    Switch
      { scrutinee = lambda context scrutinee
      ; n_consts = cases.sw_numconsts
      ; n_blocks = cases.sw_numblocks
      ; consts = List.map (switch_case context) cases.sw_consts
      ; blocks = List.map (switch_case context) cases.sw_blocks
      ; failaction = Option.map (lambda context) cases.sw_failaction
      }
  | Ltrywith (body, id, _, handler, _) ->
    Try_with
      { body = lambda context body
      ; handler = lambda (bind_variables [id] context) handler
      }
  | Lvar id -> Var { de_bruijn = de_bruijn context id }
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

and lfunction (context : context) (body : Lambda.lambda)
    : Lambda.lparam list -> Model.Expr.t =
  function
  | [] -> lambda context body
  | { name; _ } :: params ->
    Function { body = lfunction (bind_variables [name] context) body params }

and structured_constant : Lambda.structured_constant -> Model.Value.t =
  begin function
  | Const_base c -> constant c
  | Const_block (tag, fields) ->
    let values = List.map structured_constant fields in
    Indirection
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
  Indirection
    (No_mutable_fields
       { block =
           { tag = Obj.custom_tag
           ; contents = Custom { operations; payload } } })

and constant : Typedtree.constant -> Model.Value.t =
  begin function
  | Const_int bits_above_lsb -> Immediate { bits_above_lsb }
  | Const_char c -> Immediate { bits_above_lsb = Char.code c }
  | Const_int32 payload -> custom Boxed_int32 (Int64.of_int32 payload)
  | Const_int64 payload -> custom Boxed_int64 payload
  | Const_nativeint payload ->
    custom Boxed_nativeint (Int64.of_nativeint payload)
  | Const_string (s, _, _) ->
    let bytes = List.map Char.code (List.of_seq (String.to_seq s)) in
    Indirection
      (No_mutable_fields
         { block = { tag = Obj.string_tag; contents = Bytes { bytes } } })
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
  | Pgetpredef id -> Predef_exception { name = Ident.name id }
  | Pgetglobal (compilation_unit, _) ->
    Compilation_unit
      { name = Compilation_unit.to_global_name_exn compilation_unit }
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
  | Pobj_magic _ | Popaque _ | Pbytes_to_string | Pbytes_of_string ->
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
      let width, operation = binary_operation operation in
      Scalar_operation
        (Binary
           { width
           ; operation
           ; lhs = lambda context lhs
           ; rhs = lambda context rhs
           })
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
           { source = scalar_integral_width src
           ; destination = scalar_integral_width dst
           ; arg = lambda context arg
           })
    | [] | _ :: _ :: _ ->
      raise
        (Error.Message "Unary scalar operation requires exactly one argument")
    end
  | Unary _ as operation ->
    let operation =
      Scalar.Operation.map operation ~f:(fun _ -> Scalar.Any_locality_mode)
    in
    raise
      (Error.Message
         ("Unary scalar operation not yet implemented: "
          ^ Scalar.Operation.to_string operation))

and switch_case
    (context : context)
    ((case, body_if_matched) : (int * Lambda.lambda))
    : Model.Expr.switch_case =
  { case
  ; body_if_matched = lambda context body_if_matched
  }

let impl = lambda { variables = []; labels = [] }

module Module_indices = struct
  type t =
    { absent : Ident.t list
    ; present : Ident.t list
    }

  let push (item : Types.signature_item) ({ absent; present } : t) : t =
    let id = Types.signature_item_id item in
    if Includemod.is_runtime_component item
    then { absent; present = id :: present }
    else { absent = id :: absent; present }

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
      (fun index id -> if matches id then Some index else None)
      present

  let find_absent (matches : Ident.t -> bool) ({ absent; _ } : t)
      : int option =
    List.find_mapi
      (fun index id -> if matches id then Some index else None)
      absent
end

let predef : string -> Model.predef = function
  | "array" -> Array
  | "atomic_loc" -> Atomic_loc
  | "bool" -> Bool
  | "bytes" -> Bytes
  | "char" -> Char
  | "exn" -> Exn
  | "extension_constructor" -> Extension_constructor
  | "float" -> Float
  | "int" -> Int
  | "int32" -> Int32
  | "int64" -> Int64
  | "lazy_t" -> Lazy_t
  | "list" -> List
  | "nativeint" -> Nativeint
  | "option" -> Option
  | "or_null" -> Or_null
  | "string" -> String
  | "unit" -> Unit
  | other ->
    raise
      (Error.Message
         (Format.sprintf "predef not yet implemented: %s" other))

let rec expr_address (context : context)
    : Env.address -> Model.Expr.t = function
  | Aunit (compilation_unit, _) ->
    Compilation_unit
      { name = Compilation_unit.to_global_name_exn compilation_unit }
  | Adot (prefix, _, index) ->
    Field { within = expr_address context prefix; index }
  | Alocal id -> Var { de_bruijn = de_bruijn context id }

let expr_path ~(env : Env.t) (context : context) (path : Path.t) : Model.Expr.t =
  let Types.{ val_kind; val_type; _ } =
    Env.find_value path env
    |> Subst.Lazy.force_value_description
  in
  match val_kind with
  | Val_reg _ -> Env.find_value_address path env |> expr_address context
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

let rec module_path ~(module_context : Module_indices.t list)
    : Env.address -> Model.module_path = function
  | Aunit (compilation_unit, _) ->
    Compilation_unit
      { name = Compilation_unit.to_global_name_exn compilation_unit }
  | Adot (prefix, _, index) ->
    Submodule { within = module_path ~module_context prefix; index }
  | Alocal id ->
    let find (de_bruijn : int) (module_indices : Module_indices.t) =
      Module_indices.find_present (Ident.same id) module_indices
      |> Option.map (fun index ->
           Model.Submodule { within = In_context { de_bruijn }; index })
    in
    begin match List.find_mapi find module_context with
    | Some submodule -> submodule
    | None ->
      raise
        (Error.Message
           (Format.asprintf "module not in scope: %a" Ident.print id))
    end

let spec_constant : Spec.constant -> Model.Value.t = function
  | Const_int bits_above_lsb -> Immediate { bits_above_lsb }

let spec_constructor ~(env : Env.t) ({ type_path; name } : Spec.constructor)
    (args : (Model.Expr.t * Spec.sort) list) : Model.Expr.t =
  let constructors =
    match Env.find_type_descrs type_path env with
    | Type_variant (constructors, _, _) -> constructors
    | _ -> Misc.fatal_error "Convert.spec_constructor: not a variant"
  in
  let constructor =
    List.find
      (fun (c : Data_types.constructor_description) ->
         String.equal c.cstr_name name)
      constructors
  in
  let all_values =
    List.for_all
      (fun (_, (sort : Spec.sort)) ->
         match sort with Base Scannable -> true | _ -> false)
      args
  in
  match constructor, List.map fst args with
  | { cstr_tag = Ordinary { runtime_tag; _ }
    ; cstr_repr = Variant_boxed _
    ; cstr_constant = true
    ; _ }, [] ->
    Value (Immediate { bits_above_lsb = runtime_tag })
  | { cstr_tag = Ordinary { runtime_tag; _ }
    ; cstr_repr = Variant_boxed _
    ; cstr_inlined = None
    ; cstr_constant = false
    ; _ }, (_ :: _ as args) when all_values ->
    let make_block : Model.Expr.Primitive.t =
      Make_block
        { mutability = Immutable; n_fields = List.length args; tag = runtime_tag }
    in
    List.fold_left
      (fun func arg -> Model.Expr.Apply { func; arg })
      (Model.Expr.Primitive make_block)
      args
  | _ ->
    raise
      (Error.Message
         (Format.sprintf "constructor not yet implemented: %s" name))

let rec spec_expr ~(env : Env.t) (context : context)
    : Spec.expression -> Model.Expr.t = function
  | Sexp_var id -> Var { de_bruijn = de_bruijn context id }
  | Sexp_constant c -> Value (spec_constant c)
  | Sexp_construct (constructor, args) ->
    spec_constructor ~env constructor
      (List.map (fun (arg, sort) -> spec_expr ~env context arg, sort) args)
  | Sexp_apply (func, args) ->
    List.fold_left
      (fun func (_, arg, _) ->
         Model.Expr.Apply { func; arg = spec_expr ~env context arg })
      (spec_expr ~env context func)
      args
  | Sexp_global path -> expr_path ~env context path

let rec val_type
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    ~(type_context : Types.type_expr list)
    (t : Types.type_expr)
    : Model.val_type =
  match Types.get_desc t with
  | Tarrow (_, domain, codomain, _) ->
    Arrow
      { domain = val_type ~env ~module_context ~type_context domain
      ; codomain = val_type ~env ~module_context ~type_context codomain
      }
  | Tconstr (path, args, _) ->
    Constr
      { constr = type_constr ~env ~module_context path
      ; args = List.map (val_type ~env ~module_context ~type_context) args
      }
  | Tpackage package ->
    First_class_module
      { signature =
          Typemod.modtype_of_package env Location.none package
          |> module_type ~env ~module_context
      }
  | Tpoly (body, variables) ->
    poly ~env ~module_context ~type_context body variables
  | Ttuple components ->
    Product
      { components =
          List.map
            (fun (_, t) -> val_type ~env ~module_context ~type_context t)
            components
      }
  | Tvar _ ->
    begin match List.find_index (Types.eq_type t) type_context with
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
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    : Path.t -> Model.type_constr = function
  | Pident id when Ident.is_predef id -> Predef (predef (Ident.name id))
  | Pident id ->
    let find (de_bruijn : int) (module_indices : Module_indices.t) =
      Module_indices.find_absent (Ident.same id) module_indices
      |> Option.map (fun index ->
           Model.In_module
             { within = In_context { de_bruijn }; index })
    in
    begin match List.find_mapi find module_context with
    | Some submodule -> submodule
    | None ->
      raise
        (Error.Message
           (Format.asprintf "type constructor not in scope: %a" Ident.print id))
    end
  | (Pdot (prefix, name) as qualified) ->
    let Types.{ md_type; _ } = Env.find_module prefix env in
    let module_indices =
      Mtype.scrape_alias env md_type |> Module_indices.of_module_type
    in
    let named id = String.equal (Ident.name id) name in
    begin match Module_indices.find_absent named module_indices with
    | Some index ->
      In_module
        { within = module_path ~module_context (Env.find_module_address prefix env)
        ; index
        }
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
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    ~(type_context : Types.type_expr list)
    (body : Types.type_expr)
    : Types.type_expr list -> Model.val_type = function
  | [] -> val_type ~env ~module_context ~type_context body
  | var :: variables ->
    let type_context = var :: type_context in
    Poly { body = poly ~env ~module_context ~type_context body variables }

and type_decl
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    (id : Ident.t)
    (decl : Types.type_declaration)
    : Model.type_decl =
  match decl.type_private with
  | Public ->
    { manifest =
        Option.map
          (val_type ~env ~module_context ~type_context:decl.type_params)
          decl.type_manifest
    ; arity = decl.type_arity
    }
  | Private ->
    raise
      (Error.Message
         (Format.asprintf
            "Type declaration not yet implemented: %a"
            (Printtyp.type_declaration id) decl))

and module_type
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    (modtype : Types.module_type)
    : Model.module_type =
  match Mtype.scrape_alias env modtype with
  | Mty_signature items ->
    Signature (signature ~env ~module_context items)
  | Mty_functor (parameter, result, _, _) ->
    begin match parameter with
    | Named (Some id, parameter, _) ->
      let parameter = Mtype.scrape env parameter in
      let module_indices = Module_indices.{ absent = []; present = [id] } in
      Functor
        { parameter =
            Applicative
              (module_type ~env ~module_context parameter)
        ; result =
            module_type
              ~env:(Env.add_module id Mp_present parameter env)
              ~module_context:(module_indices :: module_context)
              result
        }
    | Unit ->
      Functor
        { parameter = Generative
        ; result = module_type ~env ~module_context result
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
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    (items : Types.signature)
    : Model.signature =
  let env = Env.add_signature items env in
  let module_indices = Module_indices.of_signature items in
  let module_context = module_indices :: module_context in
  List.fold_right
    (signature_item ~env ~module_context)
    items
    Model.{ absent = []; present = [] }

and signature_item
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    (item : Types.signature_item)
    ({ absent; present } : Model.signature)
    : Model.signature =
  if Includemod.is_runtime_component item
  then
    let item =
      signature_item_present_at_runtime ~env ~module_context item
    in
    { absent; present = item :: present }
  else
    let item = signature_item_absent_at_runtime ~env ~module_context item in
    { absent = item :: absent; present }

and signature_item_absent_at_runtime
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    : Types.signature_item -> Model.module_item_absent_at_runtime = function
  | Sig_law (_, decl, _) -> Law (law decl ~env ~module_context)
  | Sig_type (id, decl, _, _) -> Type (type_decl ~env ~module_context id decl)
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
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    : Types.signature_item -> Model.module_item_present_at_runtime = function
  | Sig_value (_, { val_type = ty; _ }, _) ->
    let free_variables = Ctype.free_variables ty in
    Val (poly ~env ~module_context ~type_context:[] ty free_variables)
  | Sig_module (_, _, { md_type }, _, _) ->
    Module (module_type ~env ~module_context md_type)
  | Sig_typext _ -> Type_extension
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "module item present at runtime not yet implemented: %a"
            Printtyp.signature [other]))

and law
    ~(env : Env.t)
    ~(module_context : Module_indices.t list)
    ({ law_params; law_assumptions; law_conclusion; _ } : Types.law_declaration)
    : Model.law_decl =
  let law_param_ids, law_param_types = List.split law_params in
  let context =
    { variables = []; labels = [] }
    |> List.fold_right
         (fun Module_indices.{ present; _ } -> bind_variables present)
         module_context
    |> bind_variables law_param_ids
  in
  let type_context = law_param_types |> Ctype.free_variables_list in
  { params =
      List.map (val_type ~env ~module_context ~type_context) law_param_types
  ; assumptions = List.map (spec_expr ~env context) law_assumptions
  ; conclusion = (spec_expr ~env context) law_conclusion
  }

let intf
    ({ sig_final_env; sig_type; _ } : Typedtree.signature)
    : Model.module_type =
  Signature (signature ~env:sig_final_env ~module_context:[] sig_type)
