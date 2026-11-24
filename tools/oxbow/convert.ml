type context =
  { variables : Ident.t list
  ; labels : Static_label.t list
  }

let bind_variables (ids : Ident.t list) (context : context) : context =
  { context with variables = List.rev_append ids context.variables }

let tagged_int (integral : _ Scalar.Integral.t) : unit =
  match integral with
  | Value (Taggable Int) -> ()
  | other ->
    raise
      (Error.Message
         ("Integral scalar type not yet implemented: "
          ^ Scalar.Integral.to_string (Scalar.Integral.ignore_locality other)))

let int_op
    : Scalar.Operation.Binary.Int_op.t ->
      Model.Expr.Scalar_operation.Binary.Integral.t = function
  | Add -> Add
  | Sub -> Sub
  | Mod (Safe, Signed) -> Mod
  | other ->
    raise
      (Error.Message
         ("Integer operation not yet implemented: "
          ^ Scalar.Operation.Binary.Int_op.to_string other))

let shift_op
    : Scalar.Operation.Binary.Shift_op.t ->
      Model.Expr.Scalar_operation.Binary.Shift.t = function
  | Asr -> Asr
  | other ->
    raise
      (Error.Message
         ("Shift operation not yet implemented: "
          ^ Scalar.Operation.Binary.Shift_op.to_string other))

let integer_comparison
    : Scalar.Integer_comparison.t ->
      Model.Expr.Scalar_operation.Binary.Integer_comparison.t = function
  | Cne -> Ne
  | Clt -> Lt
  | Cgt -> Gt
  | Cle -> Le
  | other ->
    raise
      (Error.Message
         ("Integer comparison not yet implemented: "
          ^ Scalar.Integer_comparison.to_string other))

let binary_operation
    : _ Scalar.Operation.Binary.t -> Model.Expr.Scalar_operation.Binary.t =
  function
  | Integral (integral, op) ->
    tagged_int integral;
    Integral (int_op op)
  | Shift (integral, op, _) ->
    tagged_int integral;
    Shift (shift_op op)
  | Icmp (integral, comparison) ->
    tagged_int integral;
    Integer_comparison (integer_comparison comparison)
  | other ->
    let other =
      Scalar.Operation.Binary.map other ~f:(fun _ -> Scalar.Any_locality_mode)
    in
    raise
      (Error.Message
         ("Binary scalar operation not yet implemented: "
          ^ Scalar.Operation.to_string (Binary other)))

let rec lambda (context : context)
    : Lambda.lambda -> Model.Expr.t =
  begin function
  | Lapply { ap_func; ap_args; _ } ->
    let fold (func : Model.Expr.t) (arg : Lambda.lambda) : Model.Expr.t =
      Apply { func; arg = lambda context arg }
    in
    List.fold_left fold (lambda context ap_func) ap_args
  | Lconst (c : Lambda.structured_constant) ->
    Value { value = structured_constant c }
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
  | Lswitch (scrutinee, cases, _, _) ->
    Switch
      { scrutinee = lambda context scrutinee
      ; n_consts = cases.sw_numconsts
      ; n_blocks = cases.sw_numblocks
      ; consts = List.map (switch_case context) cases.sw_consts
      ; blocks = List.map (switch_case context) cases.sw_blocks
      ; failaction = Option.map (lambda context) cases.sw_failaction
      }
  | Lvar id ->
    begin match List.find_index (Ident.same id) context.variables with
    | Some de_bruijn -> Var { de_bruijn }
    | None ->
      raise
        (Error.Message
           (Format.asprintf "variable not in scope: %a" Ident.print id))
    end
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
      { indirection =
          Immutable { block = { tag; contents = Values { values } } }
      }
  | other ->
    raise
      (Error.Message
         (Format.asprintf
            "Structured constant not yet implemented: %a"
            Printlambda.structured_constant other))
  end

and constant : Typedtree.constant -> Model.Value.t =
  begin function
  | Const_int bits_above_lsb -> Immediate { bits_above_lsb }
  | Const_string (s, _, _) ->
    let bytes = List.map Char.code (List.of_seq (String.to_seq s)) in
    Indirection
      { indirection =
          Immutable
            { block = { tag = Obj.string_tag; contents = Bytes { bytes } } }
      }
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
    Primitive { primitive; args = List.map (lambda context) args }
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
  | Pgetglobal (compilation_unit, _) ->
    Compilation_unit
      { name = Compilation_unit.to_global_name_exn compilation_unit }
  | Pmakeblock (tag, mutability, _, _) ->
    Block
      { tag
      ; mutability =
          begin match mutability with
          | Immutable | Immutable_unique -> Immutable
          | Mutable -> Mutable
          end
      ; fields = List.map (lambda context) args
      }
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
  | Pccall { prim_name; _ } -> primitive (C_call { name = prim_name })
  | Pphys_equal Eq -> primitive Physical_equality
  | Pphys_equal Noteq ->
    Primitive
      { primitive = Not
      ; args = [ primitive Physical_equality ]
      }
  | Praise (Raise_regular | Raise_reraise | Raise_notrace) -> primitive Raise
  | Psequand -> primitive Sequential_and
  | Psequor -> primitive Sequential_or
  | Psetfield_computed _ -> primitive Set_field_computed
  | Pscalar operation -> scalar_operation context args operation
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
        { operation =
            Binary
              { operation = binary_operation operation
              ; lhs = lambda context lhs
              ; rhs = lambda context rhs
              }
        }
    | [] | [_] | _ :: _ :: _ :: _ ->
      raise
        (Error.Message
           "Binary scalar operation requires exactly two arguments")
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
  type module_item_present_at_runtime =
    | Module of Ident.t * Types.module_type
    | Val of Ident.t * Types.type_expr
    | Exception of Ident.t

  type t =
    { absent : (Ident.t * Types.type_declaration) list
    ; present : module_item_present_at_runtime list
    }

  let push (item : Types.signature_item) (parts : t) : t =
    match item with
    | Sig_type (id, decl, _, _) ->
      { parts with absent = (id, decl) :: parts.absent }
    | Sig_value (id, { val_type; val_kind = Val_reg _; _ }, _) ->
      { parts with present = Val (id, val_type) :: parts.present }
    | Sig_module (id, Mp_present, { md_type; _ }, _, _) ->
      { parts with
        present = Module (id, md_type) :: parts.present
      }
    | Sig_typext (id, _, _, _) ->
      { parts with present = Exception id :: parts.present }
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
    List.fold_right push items
      { absent = []; present = [] }

  let of_module_type : Types.module_type -> t = function
    | Mty_signature items -> of_items items
    | other ->
      raise
        (Error.Message
           (Format.asprintf
              "Module type not yet implemented: %a"
              Printtyp.modtype other))

  let find_module (matches : Ident.t -> bool) (parts : t)
      : (int * Types.module_type) option =
    List.find_mapi
      (fun index -> function
         | Module (id, md_type) when matches id -> Some (index, md_type)
         | Module _ | Val _ | Exception _ -> None)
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
    | Pident id as path when Ident.is_predef id ->
      if Path.same path Predef.path_array then Predef Array else
      if Path.same path Predef.path_bool then Predef Bool else
      if Path.same path Predef.path_bytes then Predef Bytes else
      if Path.same path Predef.path_char then Predef Char else
      if Path.same path Predef.path_exn then Predef Exn else
      if Path.same path Predef.path_float then Predef Float else
      if Path.same path Predef.path_int then Predef Int else
      if Path.same path Predef.path_int32 then Predef Int32 else
      if Path.same path Predef.path_list then Predef List else
      if Path.same path Predef.path_option then Predef Option else
      if Path.same path Predef.path_or_null then Predef Or_null else
      if Path.same path Predef.path_string then Predef String else
      if Path.same path Predef.path_unit then Predef Unit else
      raise
        (Error.Message
           (Format.sprintf "predef not yet implemented: %s" (Ident.name id)))
    | path ->
      let within, index =
        higher_order ~module_variables ~what:"Type"
          ~find:Signature_parts.find_type ~path
      in
      Type_constr_field { within; index }
end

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
  match decl.type_kind, decl.type_manifest, decl.type_private with
  | Type_abstract _, _, Public | _, Some _, Public ->
    { manifest =
        Option.map
          (val_type ~env ~module_variables ~type_variables:decl.type_params)
          decl.type_manifest
    ; arity = decl.type_arity
    }
  | _ ->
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
  { absent =
      List.map
        (fun (id, td) -> type_decl ~env ~module_variables id td)
        parts.absent
  ; present =
      List.map
        (module_item_present_at_runtime ~env ~module_variables)
        parts.present
  }

and module_item_present_at_runtime
    ~(env : Env.t)
    ~(module_variables : Signature_parts.t list)
    : Signature_parts.module_item_present_at_runtime ->
      Model.module_item_present_at_runtime = function
  | Module (_, md_type) -> Module (module_type ~env ~module_variables md_type)
  | Val (_, ty) ->
    Val
      (poly ~env ~module_variables ~type_variables:[] ty
         (Ctype.free_variables ty))
  | Exception id ->
    raise
      (Error.Message
         (Format.asprintf "Exception not yet implemented: %a" Ident.print id))

let intf ({ sig_type; _ } : Typedtree.signature) : Model.module_type =
  signature ~env:Env.empty ~module_variables:[] sig_type
