type t =
  { idents : Types.type_expr Ident.Tbl.t
  ; uids : Types.type_expr Shape.Uid.Tbl.t
  ; laws : Types.law_declaration Ident.Tbl.t
  ; env : Env.t
  ; signature : Types.signature
  }

let env t = t.env
let signature t = t.signature

let find t ident uid =
  if Shape.Uid.for_actual_declaration uid
  then Shape.Uid.Tbl.find_opt t.uids uid
  else Ident.Tbl.find_opt t.idents ident

let find_law t ident = Ident.Tbl.find_opt t.laws ident

let add_ident
    ({ idents; _ } : t)
    (ident : Ident.t)
    (ty : Types.type_expr)
    : unit =
  (*
  if Ident.Tbl.mem idents ident
  then
    raise (Error.Message (Format.asprintf "duplicate ID: %a" Ident.print ident))
  else
  *)
  Ident.Tbl.replace idents ident ty

let add_uid
    ({ uids; _ } : t)
    (uid : Shape.Uid.t)
    (ty : Types.type_expr)
    : unit =
  (*
  if Shape.Uid.Tbl.mem uids uid
  then
    raise
      (Error.Message (Format.asprintf "duplicate UID: %a" Shape.Uid.print uid))
  else
  *)
  Shape.Uid.Tbl.replace uids uid ty

let add
    (t : t)
    (ident : Ident.t)
    (uid : Shape.Uid.t)
    (ty : Types.type_expr)
    : unit =
  add_ident t ident ty;
  add_uid t uid ty

let scrape_function
    (t : t)
    : Typedtree.function_body -> unit = function
  | Tfunction_cases { fc_cases; fc_param; fc_param_debug_uid; _ } ->
    List.iter
      (fun ({ c_lhs = { pat_type; _ }; _ } : _ Typedtree.case) ->
         add t fc_param fc_param_debug_uid pat_type)
      fc_cases
  | Tfunction_body _ -> ()

let scrape_comprehension
    (t : t)
    ({ comp_clauses; _ } : Typedtree.comprehension)
    : unit =
  List.iter
    (function
     | Typedtree.Texp_comp_for bindings ->
       List.iter
         (fun
              ({ comp_cb_iterator; _ }
                 : Typedtree.comprehension_clause_binding) ->
            match comp_cb_iterator with
            | Texp_comp_range { ident; ident_debug_uid; _ } ->
              add t ident ident_debug_uid Predef.type_int
            | Texp_comp_in _ -> ())
         bindings
     | Typedtree.Texp_comp_when _ -> ())
    comp_clauses

let scrape_class_expr
    (t : t)
    (iter : Tast_iterator.iterator)
    (expr : Typedtree.class_expr)
    : unit =
  begin match expr.cl_desc with
  | Tcl_fun (_, _, bindings, _, _) | Tcl_let (_, _, bindings, _) ->
    List.iter
      (fun (ident, ({ exp_type; _ } : Typedtree.expression)) ->
         add_ident t ident exp_type)
      bindings
  | _ -> ()
  end;
  Tast_iterator.default_iterator.class_expr iter expr

let scrape_class_field
    (t : t)
    (iter : Tast_iterator.iterator)
    (field : Typedtree.class_field)
    : unit =
  begin match field.cf_desc with
  | Tcf_val (_, _, ident, kind, _) ->
    add_ident t ident
      begin match kind with
      | Tcfk_virtual { ctyp_type; _ } -> ctyp_type
      | Tcfk_concrete (_, { exp_type; _ }) -> exp_type
      end
  | _ -> ()
  end;
  Tast_iterator.default_iterator.class_field iter field

let scrape_value_description
    (t : t)
    (iter : Tast_iterator.iterator)
    (vdesc : Typedtree.value_description)
    : unit =
  add t vdesc.val_id vdesc.val_val.val_uid vdesc.val_val.val_type;
  Tast_iterator.default_iterator.value_description iter vdesc

let scrape_law_declaration
    (t : t)
    (iter : Tast_iterator.iterator)
    (ldecl : Typedtree.law_declaration)
    : unit =
  Ident.Tbl.replace t.laws ldecl.law_id ldecl.law_law;
  List.iter
    (fun ({ lp_id; lp_type = { ctyp_type; _ }; _ } : Typedtree.law_param) ->
       add_ident t lp_id ctyp_type)
    ldecl.law_params;
  Tast_iterator.default_iterator.law_declaration iter ldecl

let scrape_pat
    (t : t)
    (iter : Tast_iterator.iterator)
    (pat : _ Typedtree.general_pattern)
    : unit =
  Typedtree.pat_bound_idents_full pat
  |> List.iter (fun (ident, _, ty, uid, _) -> add t ident uid ty);
  Tast_iterator.default_iterator.pat iter pat

let scrape_expr
    (t : t)
    (iter : Tast_iterator.iterator)
    (expr : Typedtree.expression)
    : unit =
  begin match expr.exp_desc with
  | Texp_function { params; body; _ } ->
    List.iter
      (fun
           ({ fp_param; fp_param_debug_uid; fp_kind; _ }
              : Typedtree.function_param) ->
         add t fp_param fp_param_debug_uid
           begin match fp_kind with
           | Tparam_pat { pat_type; _ } -> pat_type
           | Tparam_optional_default ({ pat_type; _}, _, _) ->
             Predef.type_option pat_type
           end)
      params;
    scrape_function t body
  | Texp_for { for_id; for_debug_uid; _ } ->
    add t for_id for_debug_uid Predef.type_int
  | Texp_letop { param; param_debug_uid; body; _ } ->
    add t param param_debug_uid body.c_lhs.pat_type
  | Texp_list_comprehension comp | Texp_array_comprehension (_, _, comp) ->
    scrape_comprehension t comp
  | _ -> ()
  end;
  Tast_iterator.default_iterator.expr iter expr

let scrape_acc (t : t) : Typedtree.structure -> unit =
  let iter : Tast_iterator.iterator =
    { Tast_iterator.default_iterator with
      class_expr = scrape_class_expr t
    ; class_field = scrape_class_field t
    ; expr = scrape_expr t
    ; law_declaration = scrape_law_declaration t
    ; pat = (fun i p -> scrape_pat t i p) (* eta-expanded for ['k. ...] *)
    ; value_description = scrape_value_description t
    }
  in
  iter.structure iter

let scrape (expr : Typedtree.structure) : t =
  let t : t =
    { idents = Ident.Tbl.create 0
    ; uids = Shape.Uid.Tbl.create 0
    ; laws = Ident.Tbl.create 0
    ; env = expr.str_final_env
    ; signature = expr.str_type
    }
  in
  scrape_acc t expr;
  t
