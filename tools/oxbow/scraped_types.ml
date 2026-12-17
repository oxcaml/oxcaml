type binding_type =
  | Value of Types.type_expr
  | Module of Types.module_type

type t =
  { idents : binding_type Ident.Tbl.t
  ; laws : Typedtree.law_declaration Ident.Tbl.t
  ; mutable declarations : Env.t
  ; signature : Types.signature
  }

let declarations t = t.declarations
let signature t = t.signature
let find t ident = Ident.Tbl.find_opt t.idents ident
let find_law t ident = Ident.Tbl.find_opt t.laws ident

let add t ident ty = Ident.Tbl.replace t.idents ident ty

let scrape_function
    (t : t)
    : Typedtree.function_body -> unit = function
  | Tfunction_cases { fc_cases; fc_param; _ } ->
    List.iter
      (fun ({ c_lhs = { pat_type; _ }; _ } : _ Typedtree.case) ->
         add t fc_param (Value pat_type))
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
            | Texp_comp_range { ident; _ } ->
              add t ident (Value Predef.type_int)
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
         add t ident (Value exp_type))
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
    let ty =
      match kind with
      | Tcfk_virtual { ctyp_type; _ } -> ctyp_type
      | Tcfk_concrete (_, { exp_type; _ }) -> exp_type
    in
    add t ident (Value ty)
  | _ -> ()
  end;
  Tast_iterator.default_iterator.class_field iter field

let scrape_value_description
    (t : t)
    (iter : Tast_iterator.iterator)
    (vdesc : Typedtree.value_description)
    : unit =
  add t vdesc.val_id (Value vdesc.val_val.val_type);
  Tast_iterator.default_iterator.value_description iter vdesc

let scrape_law_declaration
    (t : t)
    (iter : Tast_iterator.iterator)
    (ldecl : Typedtree.law_declaration)
    : unit =
  Ident.Tbl.replace t.laws ldecl.law_id ldecl;
  List.iter
    (fun ({ lp_id; lp_type = { ctyp_type; _ }; _ } : Typedtree.law_param) ->
       add t lp_id (Value ctyp_type))
    ldecl.law_params;
  Tast_iterator.default_iterator.law_declaration iter ldecl

let scrape_module_binding
    (t : t)
    (iter : Tast_iterator.iterator)
    (binding : Typedtree.module_binding)
    : unit =
  let { Typedtree.mb_id; mb_expr = { mod_type; _ }; _ } = binding in
  Option.iter (fun ident -> add t ident (Module mod_type)) mb_id;
  Tast_iterator.default_iterator.module_binding iter binding

let scrape_pat
    (t : t)
    (iter : Tast_iterator.iterator)
    (pat : _ Typedtree.general_pattern)
    : unit =
  Typedtree.pat_bound_idents_full pat
  |> List.iter (fun (ident, _, ty, _, _) -> add t ident (Value ty));
  Tast_iterator.default_iterator.pat iter pat

let scrape_expr
    (t : t)
    (iter : Tast_iterator.iterator)
    (expr : Typedtree.expression)
    : unit =
  begin match expr.exp_desc with
  | Texp_function { params; body; _ } ->
    List.iter
      (fun ({ fp_param; fp_kind; _ } : Typedtree.function_param) ->
         let ty =
           match fp_kind with
           | Tparam_pat { pat_type; _ } -> pat_type
           | Tparam_optional_default ({ pat_type; _ }, _, _) ->
             Predef.type_option pat_type
         in
         add t fp_param (Value ty))
      params;
    scrape_function t body
  | Texp_for { for_id; _ } -> add t for_id (Value Predef.type_int)
  | Texp_letmodule (Some ident, _, _, { mod_type; _ }, _) ->
    add t ident (Module mod_type)
  | Texp_letop { param; body; _ } -> add t param (Value body.c_lhs.pat_type)
  | Texp_list_comprehension comp | Texp_array_comprehension (_, _, comp) ->
    scrape_comprehension t comp
  | _ -> ()
  end;
  Tast_iterator.default_iterator.expr iter expr

let scrape (expr : Typedtree.structure) : t =
  let t =
    { idents = Ident.Tbl.create 0
    ; laws = Ident.Tbl.create 0
    ; declarations = expr.str_final_env
    ; signature = expr.str_type
    }
  in
  let structure iter (str : Typedtree.structure) =
    t.declarations <- Env.add_signature str.str_type t.declarations;
    Tast_iterator.default_iterator.structure iter str
  in
  let iter : Tast_iterator.iterator =
    { Tast_iterator.default_iterator with
      class_expr = scrape_class_expr t
    ; class_field = scrape_class_field t
    ; expr = scrape_expr t
    ; law_declaration = scrape_law_declaration t
    ; module_binding = scrape_module_binding t
    ; pat = (fun i p -> scrape_pat t i p) (* eta-expanded for ['k. ...] *)
    ; structure
    ; value_description = scrape_value_description t
    }
  in
  (* The root structure's declarations are already in [str_final_env]. *)
  Tast_iterator.default_iterator.structure iter expr;
  t
