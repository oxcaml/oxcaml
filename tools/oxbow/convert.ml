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

module Signature_parts = struct
  type module_item_absent_at_runtime =
    | Type of Types.type_declaration
    | Law of Types.law_declaration

  type module_item_present_at_runtime =
    | Module of Types.module_type
    | Val of Types.type_expr
    | Type_extension

  type t =
    { absent : (Ident.t * module_item_absent_at_runtime) list
    ; present : (Ident.t * module_item_present_at_runtime) list
    }

  let push (item : Types.signature_item) (parts : t) : t =
    match item with
    | Sig_type (id, decl, _, _) ->
      { parts with absent = (id, Type decl) :: parts.absent }
    | Sig_value (id, { val_type; val_kind = Val_reg _; _ }, _) ->
      { parts with present = (id, Val val_type) :: parts.present }
    | Sig_module (id, Mp_present, { md_type; _ }, _, _) ->
      { parts with
        present = (id, Module md_type) :: parts.present
      }
    | Sig_typext (id, _, _, _) ->
      { parts with present = (id, Type_extension) :: parts.present }
    | Sig_law (id, decl, _) ->
      { parts with absent = (id, Law decl) :: parts.absent }
    | Sig_value (_, { val_kind = Val_prim _; _ }, _)
    | Sig_module (_, Mp_absent, _, _, _)
    | Sig_modtype _
    | Sig_class_type _
    | Sig_jkind _ ->
      parts
    | other ->
      raise
        (Error.Message
           (Format.asprintf
              "Signature item not yet implemented: %a"
              Printtyp.signature [other]))

  let of_items (items : Types.signature) : t =
    List.fold_right push items { absent = []; present = [] }

  let of_module_type : Types.module_type -> t = function
    | Mty_signature items -> of_items items
    | other ->
      raise
        (Error.Message
           (Format.asprintf
              "Module type to signature parts not yet implemented: %a"
              Printtyp.modtype other))

  let find_module (matches : Ident.t -> bool) (parts : t)
      : (int * Types.module_type) option =
    List.find_mapi
      (fun index (id, present) ->
         match present with
         | Module md_type when matches id -> Some (index, md_type)
         | Module _ | Val _ | Type_extension -> None)
      parts.present

  let find_type (matches : Ident.t -> bool) (parts : t) : int option =
    List.find_index (fun (id, _) -> matches id) parts.absent
end

module Resolve = struct
  let rec higher_order
      : 'a.
        module_variables:Signature_parts.t list ->
        what:string ->
        find:((Ident.t -> bool) -> Signature_parts.t -> 'a option) ->
        path:Path.t ->
        Model.module_statics * 'a =
    fun ~module_variables ~what ~find ~path ->
    let not_found () =
      raise
        (Error.Message
           (Format.asprintf
              "%s could not resolved by path: %a"
              what
              Printtyp.path path))
    in
    match path with
    | Pident id ->
      let find_in_module_var de_bruijn module_var =
        find (Ident.same id) module_var
        |> Option.map (fun found -> de_bruijn, found)
      in
      begin match List.find_mapi find_in_module_var module_variables with
      | Some (de_bruijn, found) -> Module_var { de_bruijn }, found
      | None -> not_found ()
      end
    | Pdot (module_path, name) ->
      let within, parts = module_statics ~module_variables module_path in
      let has_name id = String.equal (Ident.name id) name in
      begin match find has_name parts with
      | Some found -> within, found
      | None -> not_found ()
      end
    | other ->
      raise
        (Error.Message
           (Format.asprintf
              "%s path not yet implemented: %a"
              what Printtyp.path other))

  and module_statics
      ~(module_variables : Signature_parts.t list)
      (path : Path.t)
      : Model.module_statics * Signature_parts.t =
    match Env.normalize_module_path None Env.empty path with
    | Pident id when Ident.is_global id ->
      let { md_type; _ } : Types.module_declaration =
        Env.find_module (Pident id) Env.empty
      in
      ( Compilation_unit { name = Ident.to_global_exn id }
      , Signature_parts.of_module_type md_type )
    | path ->
      let within, (index, md_type) =
        higher_order ~module_variables ~what:"Module"
          ~find:Signature_parts.find_module ~path
      in
      Module_field { within; index }, Signature_parts.of_module_type md_type

  let type_constr ~(module_variables : Signature_parts.t list)
      : Path.t -> Model.type_constr = function
    | Pident id when Ident.is_predef id ->
      begin match Ident.name id with
      | "array" -> Predef Array
      | "atomic_loc" -> Predef Atomic_loc
      | "bool" -> Predef Bool
      | "bytes" -> Predef Bytes
      | "char" -> Predef Char
      | "exn" -> Predef Exn
      | "extension_constructor" -> Predef Extension_constructor
      | "float" -> Predef Float
      | "int" -> Predef Int
      | "int32" -> Predef Int32
      | "int64" -> Predef Int64
      | "lazy_t" -> Predef Lazy_t
      | "list" -> Predef List
      | "nativeint" -> Predef Nativeint
      | "option" -> Predef Option
      | "or_null" -> Predef Or_null
      | "string" -> Predef String
      | "unit" -> Predef Unit
      | name ->
        raise
          (Error.Message
             (Format.sprintf "predef not yet implemented: %s" name))
      end
    | path ->
      let within, index =
        higher_order ~module_variables ~what:"Type"
          ~find:Signature_parts.find_type ~path
      in
      Type_constr_field { within; index }
end

let rec spec_expr
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    (context : context)
    : Spec.expression -> Model.Expr.t = function
  | Sexp_var id -> Var { de_bruijn = de_bruijn context id }
  | Sexp_global path ->
    raise
      (Error.Message
         (Format.asprintf "law global not in scope: %a"
            (Format_doc.compat Path.print) path))
  | Sexp_constant (Const_int bits_above_lsb) ->
    Value (Immediate { bits_above_lsb })
  | Sexp_apply (func, args) ->
    let apply (func : Model.Expr.t) (_, arg, _) : Model.Expr.t =
      Apply { func; arg = spec_expr ~env ~module_variables context arg }
    in
    List.fold_left apply (spec_expr ~env ~module_variables context func) args

let rec val_type
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    ~(type_variables : Types.type_expr list)
    (t : Types.type_expr)
    : Model.val_type =
  match Types.get_desc t with
  | Tarrow (_, domain, codomain, _) ->
    Arrow
      { domain = val_type ~env ~module_variables ~type_variables domain
      ; codomain = val_type ~env ~module_variables ~type_variables codomain
      }
  | Tconstr (path, args, _) ->
    Constr
      { constr = Resolve.type_constr ~module_variables path
      ; args = List.map (val_type ~env ~module_variables ~type_variables) args
      }
  | Tpackage { pack_path; pack_cstrs = [] } ->
    First_class_module
      { signature =
          Types.Mty_ident pack_path |> module_type ~env ~module_variables
      }
  | Tpoly (body, variables) ->
    poly ~env ~module_variables ~type_variables body variables
  | Ttuple components ->
    Product
      { components =
          List.map
            (fun (_, t) -> val_type ~env ~module_variables ~type_variables t)
            components
      }
  | Tvar _ ->
    begin match List.find_index (Types.eq_type t) type_variables with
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

and poly
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    ~(type_variables : Types.type_expr list)
    (body : Types.type_expr)
    : Types.type_expr list -> Model.val_type = function
  | [] -> val_type ~env ~module_variables ~type_variables body
  | var :: variables ->
    let type_variables = var :: type_variables in
    Poly { body = poly ~env ~module_variables ~type_variables body variables }

and type_decl
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    (id : Ident.t)
    (decl : Types.type_declaration)
    : Model.type_decl =
  match decl.type_private with
  | Public ->
    { manifest =
        Option.map
          (val_type ~env ~module_variables ~type_variables:decl.type_params)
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
    ~(module_variables : Signature_parts.t list)
    : Types.module_type -> Model.module_type = function
  | Mty_signature items -> signature ~env ~module_variables items
  | Mty_functor (Named (Some id, parameter, _), result, _, _) ->
    let parameter = Mtype.scrape env parameter in
    let scope : Signature_parts.t =
      { absent = []; present = [id, Module parameter] }
    in
    Functor
      { parameter = module_type ~env ~module_variables parameter
      ; result =
          module_type
            ~env:(Env.add_module id Mp_present parameter env)
            ~module_variables:(scope :: module_variables)
            result
      }
  | Mty_functor (Unit, result, _, _) ->
    Generative_functor { result = module_type ~env ~module_variables result }
  | Mty_ident path ->
    let m = Env.find_modtype path env in
    begin match m.mtd_type with
    | Some expansion -> module_type ~env ~module_variables expansion
    | None ->
      raise
        (Error.Message
           (Format.asprintf
              "Abstract module types are not supported: %a"
              Printtyp.path path))
    end
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Module type not yet implemented: %a"
            Printtyp.modtype other))

and signature
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    (items : Types.signature)
    : Model.module_type =
  let env = Env.add_signature items env in
  let parts = Signature_parts.of_items items in
  let module_variables = parts :: module_variables in
  Signature
    { absent =
        List.map
          (fun (id, absent) ->
             module_item_absent_at_runtime ~env ~module_variables id absent)
          parts.absent
    ; present =
        List.map
          (fun (_id, present) ->
             module_item_present_at_runtime ~env ~module_variables present)
          parts.present
    }

and law
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    ({ law_params; law_assumptions; law_conclusion; _ } : Types.law_declaration)
    : Model.law_decl =
  let context =
    bind_variables (List.map fst law_params) { variables = []; labels = [] }
  in
  let spec_expr = spec_expr ~env ~module_variables context in
  { params =
      List.map
        (fun (_, ty) -> val_type ~env ~module_variables ~type_variables:[] ty)
        law_params
  ; assumptions = List.map spec_expr law_assumptions
  ; conclusion = spec_expr law_conclusion
  }

and module_item_present_at_runtime
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    : Signature_parts.module_item_present_at_runtime ->
      Model.module_item_present_at_runtime = function
  | Module md_type -> Module (module_type ~env ~module_variables md_type)
  | Val ty ->
    Val
      (poly ~env ~module_variables ~type_variables:[] ty
         (Ctype.free_variables ty))
  | Type_extension -> Type_extension

and module_item_absent_at_runtime
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    (id : Ident.t)
    : Signature_parts.module_item_absent_at_runtime ->
      Model.module_item_absent_at_runtime = function
  | Type decl -> Type (type_decl ~env ~module_variables id decl)
  | Law decl -> Law (law ~env ~module_variables decl)

let intf ({ sig_type; _ } : Typedtree.signature) : Model.module_type =
  signature ~env:Env.empty ~module_variables:[] sig_type
