(******************************************************************************
 *                                  OxCaml                                    *
 *                          Simon Spies, Jane Street                          *
 * -------------------------------------------------------------------------- *
 *                               MIT License                                  *
 *                                                                            *
 * Copyright (c) 2026 Jane Street Group LLC                                   *
 * opensource-contacts@janestreet.com                                         *
 *                                                                            *
 * Permission is hereby granted, free of charge, to any person obtaining a    *
 * copy of this software and associated documentation files (the "Software"), *
 * to deal in the Software without restriction, including without limitation  *
 * the rights to use, copy, modify, merge, publish, distribute, sublicense,   *
 * and/or sell copies of the Software, and to permit persons to whom the      *
 * Software is furnished to do so, subject to the following conditions:       *
 *                                                                            *
 * The above copyright notice and this permission notice shall be included    *
 * in all copies or substantial portions of the Software.                     *
 *                                                                            *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR *
 * IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,   *
 * FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL    *
 * THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER *
 * LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING    *
 * FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER        *
 * DEALINGS IN THE SOFTWARE.                                                  *
 ******************************************************************************)

(* Overview

   A law is tested outside of the unit in which it is written and against the
   interface of the unit, so it must be "exported". That is, its identifiers
   must be re-rooted, it can only access identifiers exposed in interfaces, it
   must print successfully, etc. The re-rooting is a substitution [sigma] from
   the idents of the unit to the paths through which a test refers to them,
   e.g., [f] to [U.M.f]. The law to test is the law of the implementation after
   applying [sigma].

   The export is handled by [export]. It is instructive to think about how a
   single law [L] is handled (even though [export] collects all laws in one go):

   1. [Collect] finds the law [L] in the typed tree, together with its
      [Context]: the substitution [sigma] and the enclosing functor scopes.

   2. [Export] converts the law [L] back to parsetree expressions, rewriting
      every path with the substitution [sigma]. A path that [sigma] does not
      rewrite is printed as it is. This is fine, because [Retype] will
      subsequently reject the law.

   3. [Retype] checks that the generated parsetree expressions match [sigma(L)],
      meaning the law [L] with the substitution [sigma] applied. That is, it
      binds functor parameter modules, type checks the expressions as a law in
      an environment outside the unit, and compares the result with [sigma(L)].
      It also performs additional checks: the parameter types must (a) be
      generalized, (b) not specialize the originally written types, and (c) only
      contain named type variables. The module types of the functor parameters
      must be equivalent to those of [sigma(L)]. *)

open Types
open Typedtree
module Style = Misc.Style

type kind_construct =
  | Kind_variable
  | Addressable_kind
  | Boxed_kind
  | Kind_without_base
  | Kind_with_bound
  | Kind_of_type

type problem =
  | Not_exported of Path.t
  | Specialized of { exported : Parsetree.structure }
  | Nongeneralizable_parameter of
      { param : Ident.t;
        ty : type_expr;
        variables : type_expr list
      }
  | Anonymous_type_variable of { param : Ident.t }
  | Unprintable_kind of
      { variable : string;
        kind : Outcometree.out_jkind;
        construct : kind_construct
      }
  | Ill_typed_outside of
      { exported : Parsetree.structure;
        error : Location.error
      }
  | Different_outside of
      { exported : Parsetree.structure;
        outside : Types.law_declaration;
        inside : Types.law_declaration;
        mismatch : Includecore.law_mismatch
      }
  | Different_functor_parameter_outside of
      { exported : Parsetree.structure;
        parameter : Ident.t;
        error : Location.error
      }

type error =
  { law : Typedtree.law_declaration;
    problem : problem
  }

exception Error of Location.t * Env.t * error

let error (ld : Typedtree.law_declaration) env problem =
  raise (Error (ld.law_loc, env, { law = ld; problem }))

let global_ident name = Ident.create_scoped ~scope:Ident.lowest_scope name

module Context : sig
  module Scope : sig
    type t

    val functor_ : t -> Path.t

    val params : t -> (Ident.t * Typedtree.module_type) list

    val instance : t -> Ident.t
  end

  module Name : sig
    (** A name describes how to reach a context from the outside. *)
    type t

    val toplevel : t

    val unit : Ident.t -> t

    (** The name of a structure whose [include] adds the items [sg] to the
        surrounding structure. *)
    val inclusion : Types.signature -> t
  end

  (** A context tracks the modules and functor scopes in which a law can be
      nested. By tracking the surrounding context, it can map identifiers from
      inside the context to their name on the outside. The substitution [subst]
      applies this mapping. *)
  type t

  val modules : t -> string list

  val scopes : t -> Scope.t list

  val subst : t -> Subst.t

  val empty : t

  (** [enter_module_binding t id] enters the module binding [module M = ...],
      where [id] is the identifier of [M] ([None] for [module _ = ...]). *)
  val enter_module_binding : t -> Ident.t option -> t * Name.t

  val enter_functor :
    Env.t -> t -> Name.t -> Typedtree.functor_parameter list -> t * Name.t

  val enter_structure : t -> Name.t -> Types.signature -> t
end = struct
  module Scope = struct
    type t =
      { functor_ : Path.t;
        params : (Ident.t * Typedtree.module_type) list;
        instance : Ident.t
      }

    let create ~functor_ ~params ~instance = { functor_; params; instance }

    let functor_ t = t.functor_

    let params t = t.params

    let instance t = t.instance

    let bound_names t =
      List.map Ident.name (List.map fst t.params @ [t.instance])
  end

  module Name = struct
    type t =
      | Toplevel  (** In a toplevel phrase. *)
      | Named_module of Path.t
          (** Inside the module with the outside path [p]: the unit, a named
              module, or the instance of a functor. *)
      | Inclusion of Types.signature
          (** Inside an included structure. The [include] adds the items [sg] to
              the surrounding structure. *)
      | Inaccessible
          (** Inside a module that is not accessible from the outside, e.g.,
              [module _ = struct ... end]. *)

    let toplevel = Toplevel

    let unit id = Named_module (Pident id)

    let inclusion sg = Inclusion sg
  end

  type t =
    { paths : (Includemod.field_kind * Path.t) Ident.Map.t;
      modules : string list;
      scopes : Scope.t list
    }

  let empty = { paths = Ident.Map.empty; modules = []; scopes = [] }

  let add_path t kind id p =
    { t with paths = Ident.Map.add id (kind, p) t.paths }

  let find_path t id = Option.map snd (Ident.Map.find_opt id t.paths)

  let subst t =
    Ident.Map.fold
      (fun id ((kind : Includemod.field_kind), p) subst ->
        match kind with
        | Field_value -> Subst.add_value id p subst
        | Field_type | Field_class | Field_classtype ->
          Subst.add_type id p subst
        | Field_module -> Subst.add_module id p subst
        | Field_modtype -> Subst.add_modtype id p subst
        | Field_jkind -> Subst.add_jkind id p subst
        | Field_exception | Field_typext | Field_law -> subst)
      t.paths Subst.identity

  let enter_module_binding t id : t * Name.t =
    match id with
    | None -> t, Inaccessible
    | Some id ->
      let name : Name.t =
        (* Only modules that have a path from the outside are accessible. *)
        match find_path t id with
        | Some p -> Named_module p
        | None -> Inaccessible
      in
      { t with modules = t.modules @ [Ident.name id] }, name

  let modules t = t.modules

  let scopes t = t.scopes

  let is_bound_module env name =
    Env.without_cmis
      (fun () ->
        match Env.find_module_by_name_lazy (Longident.Lident name) env with
        | _ -> true
        | exception Not_found -> false)
      ()

  let fresh_module_names env t =
    let module Names = Misc.Stdlib.String.Set in
    let used =
      ref (Names.of_list (List.concat_map Scope.bound_names t.scopes))
    in
    fun base ->
      let rec loop i =
        let name = if i = 0 then base else base ^ Int.to_string i in
        if Names.mem name !used || is_bound_module env name
        then loop (i + 1)
        else name
      in
      let name = loop 0 in
      used := Names.add name !used;
      name

  let enter_functor env t (name : Name.t)
      (params : Typedtree.functor_parameter list) : t * Name.t =
    let generative =
      List.exists (function Unit -> true | Named _ -> false) params
    in
    match name with
    | Named_module functor_ when not generative ->
      (* We do not support generative functors at the moment and, to generate
         tests for a functor [module F (X) = struct ... end], the functor [F]
         itself must be accessible from the outside ([Named_module] here).
         Hence, in every other case the body is [Inaccessible] below: the
         functor gets no scope, and its parameters and items get no outside
         paths. *)
      let fresh = fresh_module_names env t in
      let t, params =
        List.fold_left_map
          (fun t (id, mty) ->
            let base =
              match id with Some id -> Ident.name id | None -> "Arg"
            in
            let param = global_ident (fresh base) in
            let t =
              match id with
              | Some id -> add_path t Field_module id (Pident param)
              | None -> t
            in
            t, (param, mty))
          t
          (List.filter_map
             (function Named (id, _, mty, _) -> Some (id, mty) | Unit -> None)
             params)
      in
      (* a name for the instance of the functor *)
      let instance = global_ident (fresh "I") in
      let scope = Scope.create ~functor_ ~params ~instance in
      { t with scopes = t.scopes @ [scope] }, Named_module (Pident instance)
    | Named_module _ | Toplevel | Inclusion _ | Inaccessible -> t, Inaccessible

  module Field_map = Includemod.FieldMap

  (* The items of the signature [sg] that can be referred to by their names.
     Analogous to [Includemod.build_component_table] it contains for each kind
     and name, the last exported item.  *)
  let visible sg =
    List.fold_left
      (fun map item ->
        match item_visibility item with
        | Hidden -> map
        | Exported ->
          let id, _, field = Includemod.item_ident_name item in
          Field_map.add field id map)
      Field_map.empty sg

  let enter_structure t (name : Name.t) sg =
    match name with
    | Inaccessible -> t
    | Named_module p ->
      Field_map.fold
        (fun field id t -> add_path t field.kind id (Pdot (p, field.name)))
        (visible sg) t
    | Toplevel ->
      Field_map.fold
        (fun field id t -> add_path t field.kind id (Pident id))
        (visible sg) t
    | Inclusion added ->
      let added = visible added in
      Field_map.fold
        (fun field id t ->
          let added_path =
            Option.bind (Field_map.find_opt field added) (find_path t)
          in
          match added_path with
          | Some p -> add_path t field.kind id p
          | None -> t)
        (visible sg) t
end

module Collect : sig
  (* [collect env ~unit module] collects the laws in [module]. [unit] should be
     the name of the surrounding unit, or [None] for the toplevel. *)
  val collect :
    Env.t ->
    unit:Ident.t option ->
    Typedtree.structure ->
    (Context.t * Env.t * Typedtree.law_declaration) list
end = struct
  let functor_parameters me =
    let rec loop acc (me : module_expr) =
      match me.mod_desc with
      | Tmod_functor (param, body, _) -> loop (param :: acc) body
      | Tmod_ident _ | Tmod_structure _ | Tmod_apply _ | Tmod_apply_unit _
      | Tmod_constraint _ | Tmod_unpack _ | Tmod_typed_hole ->
        List.rev acc, me
    in
    loop [] me

  let default = Tast_iterator.default_iterator

  let rec iterator env laws context : Tast_iterator.iterator =
    let structure_item (sub : Tast_iterator.iterator) item =
      match item.str_desc with
      | Tstr_law ld -> laws := (context, item.str_env, ld) :: !laws
      | Tstr_include { incl_kind = Tincl_structure; incl_type; incl_mod; _ } ->
        (* An [include] copies the items of the included structure into the
           enclosing structure under new identifiers ([incl_type]). The laws of
           the included structure refer to the originals, so the name of the
           included structure gives each original the outside path of its
           copy. *)
        let name = Context.Name.inclusion incl_type in
        visit_module_expr env laws name context incl_mod
      | _ -> default.structure_item sub item
    in
    let module_binding _sub mb =
      let context, name = Context.enter_module_binding context mb.mb_id in
      visit_module_expr env laws name context mb.mb_expr
    in
    { default with structure_item; module_binding }

  and visit_structure env laws name context str =
    let context = Context.enter_structure context name str.str_type in
    default.structure (iterator env laws context) str

  and visit_module_expr env laws name context (me : module_expr) =
    let it = iterator env laws context in
    (* Compared to the default iterator, this match passes [name] down to the
       structure and enters functors on the way. *)
    match me.mod_desc with
    | Tmod_structure str -> visit_structure env laws name context str
    | Tmod_constraint (inner, _, constr, _) -> (
      visit_module_expr env laws name context inner;
      match constr with
      | Tmodtype_explicit (mty, _) -> it.module_type it mty
      | Tmodtype_implicit -> ())
    | Tmod_functor _ ->
      let params, body = functor_parameters me in
      List.iter
        (function Named (_, _, mty, _) -> it.module_type it mty | Unit -> ())
        params;
      let context, name = Context.enter_functor env context name params in
      visit_module_expr env laws name context body
    | Tmod_ident _ | Tmod_apply _ | Tmod_apply_unit _ | Tmod_unpack _
    | Tmod_typed_hole ->
      default.module_expr it me

  let collect env ~unit str =
    let name =
      match unit with
      | Some unit -> Context.Name.unit unit
      | None -> Context.Name.toplevel
    in
    let laws = ref [] in
    visit_structure env laws name Context.empty str;
    (* To make sure the tests appear in the right order, we sort the laws in
       source file order. *)
    List.stable_sort
      (fun (_, _, (a : law_declaration)) (_, _, (b : law_declaration)) ->
        Int.compare a.law_loc.loc_start.pos_cnum b.law_loc.loc_start.pos_cnum)
      (List.rev !laws)
end

module Export : sig
  val law :
    Context.t ->
    subst:Subst.t ->
    Env.t ->
    Typedtree.law_declaration ->
    Laws_data.law
end = struct
  module Jkind_of_outcometree = struct
    open Outcometree

    exception Unsupported of kind_construct

    let mk pjka_desc : Parsetree.jkind_annotation =
      { pjka_loc = Location.none; pjka_desc }

    let abbreviation name =
      mk (Pjk_abbreviation (Location.mknoloc (Longident.Lident name)))

    let with_axes jkind = function
      | [] -> jkind
      | axes -> mk (Pjk_operator (jkind, List.map Location.mknoloc axes))

    let rec jkind : out_jkind -> Parsetree.jkind_annotation = function
      | Ojkind_const const -> jkind_const const
      | Ojkind_product ks -> mk (Pjk_product (List.map jkind ks))
      | Ojkind_var _ -> raise (Unsupported Kind_variable)
      | Ojkind_addressable _ -> raise (Unsupported Addressable_kind)
      | Ojkind_box _ -> raise (Unsupported Boxed_kind)
      | Ojkind_inherit k -> mk (Pjk_inherit (jkind k))

    and jkind_const : out_jkind_const -> Parsetree.jkind_annotation = function
      | Ojkind_const_default -> mk Pjk_default
      | Ojkind_const_abbreviation (name, axes) ->
        with_axes (abbreviation name) axes
      | Ojkind_const_mod (Some base, modes) ->
        mk
          (Pjk_mod
             ( jkind_const base,
               List.map (fun m -> Location.mknoloc (Parsetree.Pmode m)) modes ))
      | Ojkind_const_mod (None, _) -> raise (Unsupported Kind_without_base)
      | Ojkind_const_with _ -> raise (Unsupported Kind_with_bound)
      | Ojkind_const_kind_of _ -> raise (Unsupported Kind_of_type)
      | Ojkind_const_product consts ->
        mk (Pjk_product (List.map jkind_const consts))
  end

  let variable env ld var =
    match get_desc var with
    | Tvar { name = Some name; jkind } ->
      let jkind_annotation =
        match Out_type.tree_of_jkind env jkind with
        | None -> None
        | Some kind -> (
          try Some (Jkind_of_outcometree.jkind kind)
          with Jkind_of_outcometree.Unsupported construct ->
            error ld env (Unprintable_kind { variable = name; kind; construct })
          )
      in
      Some (name, jkind_annotation)
    | _ -> None

  let variables env (ld : Typedtree.law_declaration) =
    let _, variables =
      List.fold_left
        (fun acc (_, ty) ->
          List.fold_left
            (fun (seen, variables) var ->
              if Btype.TypeSet.mem var seen
              then seen, variables
              else
                ( Btype.TypeSet.add var seen,
                  Option.to_list (variable env ld var) @ variables ))
            acc
            (List.rev (Ctype.free_non_row_variables_of_list [ty])))
        (Btype.TypeSet.empty, []) ld.law_law.law_params
    in
    List.rev variables

  let subst_path subst (ns : Untypeast.ident_namespace) p =
    match ns with
    | Value -> Subst.value_path subst p
    | Type | Class | Class_type -> Subst.type_path subst p
    | Module -> Subst.module_path subst p
    | Module_type -> Subst.modtype_path subst p
    | Extension_constructor ->
      (* Known to be wrong: the path of an extension constructor is not
         rewritten. It is safe, because [Retype] rejects the law if the path
         cannot be referred to from outside. *)
      p

  (** [print_path] is the key function that rewrites identifiers. It looks up
      their new path via the substitution [subst]. *)
  let print_path ~subst ns p = Untypeast.lident_of_path (subst_path subst ns p)

  (* A type is printed as it is written, with three exceptions:

     - [M.(t)] is printed as [t]. The identifiers of [t] are printed as the
       paths that they resolved to, so the open is not needed, and [M] as it
       is written may not exist outside.
     - A type variable of the law is printed with its kind from [variables]
       at every occurrence, e.g., [('a : immediate)]. Each printed type can
       then be type checked on its own, and the kind does not use a kind
       abbreviation of the unit.
     - Below a [Ttyp_poly] that binds a variable with the name of a type
       variable of the law, the name is the bound variable, which is printed
       as it is written. *)
  let rec typ ~subst ~variables (sub : Untypeast.mapper)
      (cty : Typedtree.core_type) =
    match cty.ctyp_desc with
    | Ttyp_open (_, _, cty) -> sub.typ sub cty
    | Ttyp_var (Some name, _) when List.mem_assoc name variables ->
      { (Untypeast.default_mapper.typ sub cty) with
        ptyp_desc = Ptyp_var (name, List.assoc name variables)
      }
    | Ttyp_poly (bound, _) when variables <> [] ->
      let bound = List.map fst bound in
      let variables =
        List.filter (fun (v, _) -> not (List.mem v bound)) variables
      in
      let sub' = untype_mapper ~subst ~variables in
      Untypeast.default_mapper.typ sub' cty
    | _ -> Untypeast.default_mapper.typ sub cty

  and untype_mapper ~subst ~variables =
    { Untypeast.default_mapper with
      ident = (fun _ ns p lid -> { lid with txt = print_path ~subst ns p });
      typ = typ ~subst ~variables
    }

  let scope ~subst sc : Laws_data.scope =
    let m = untype_mapper ~subst ~variables:[] in
    let param (param, mty) = Ident.name param, m.module_type m mty in
    { scope_functor = print_path ~subst Module (Context.Scope.functor_ sc);
      scope_params = List.map param (Context.Scope.params sc);
      scope_instance = Ident.name (Context.Scope.instance sc)
    }

  let law context ~subst env (ld : Typedtree.law_declaration) : Laws_data.law =
    let law_type_variables = variables env ld in
    let m = untype_mapper ~subst ~variables:law_type_variables in
    let param (p : law_param) = Ident.name p.lp_id, m.typ m p.lp_type in
    let clause (e : spec_expression) = m.expr m (Translspec.typedtree e) in
    { law_name = ld.law_name.txt;
      law_modules = Context.modules context;
      law_loc = ld.law_loc;
      law_scopes = List.map (scope ~subst) (Context.scopes context);
      law_type_variables;
      law_params = List.map param ld.law_params;
      law_assumptions = List.map clause ld.law_assumptions;
      law_conclusion = clause ld.law_conclusion
    }
end

module Retype : sig
  val check :
    Env.t ->
    Context.t ->
    subst:Subst.t ->
    law_env:Env.t ->
    Typedtree.law_declaration ->
    Laws_data.law ->
    unit
end = struct
  (* In [check], to check the law exports successfully, we use [retype]
     followed by [check_exported_matches_original]. That is, we (1) turn the
     law fragments into the parsetree expression for:
     {[
       (* one argument for each argument of a surrounding functor, if any *)
       module _ (X : S) = struct
         (* the instance of the functor to access its values *)
         module I = F (X)
         (* the actual law *)
         law_? ...
       end
     ]}
     with [law_declaration] and [exported], (2) type check the expression with
     [type_exported], (3) extract the typed law with [exported_law], (4) apply
     a correcting substitution for the functor arguments with [rename_scopes],
     and then compare the resulting law with the original [l] _up to the
     substitution [sigma]_, where [sigma] remaps the paths of [l] to match the
     right paths on the outside.

     In [check], besides the above, we additionally perform several checks:
     [check_generalized], [check_exported], [check_functor_params],
     [check_not_specialized], and [check_named] (explained below).*)

  (* Parstree expression for [law_?] from the law fragments. *)
  let law_declaration (printed : Laws_data.law) : Parsetree.law_declaration =
    { plaw_name = Location.mkloc printed.law_name printed.law_loc;
      plaw_params =
        List.map
          (fun (name, (styp : Parsetree.core_type)) ->
            Location.mkloc name styp.ptyp_loc, Some styp)
          printed.law_params;
      plaw_assumptions = printed.law_assumptions;
      plaw_conclusion = printed.law_conclusion;
      plaw_attributes = [];
      plaw_loc = printed.law_loc
    }

  (* Parstree expression for the exported law in the surrounding module, e.g.,
     [module _ (X : S) = struct module I = F (X) law_? ... end]. *)
  let exported (printed : Laws_data.law) : Parsetree.structure =
    let open Ast_helper in
    let module_ name me = Str.module_ (Mb.mk (Location.mknoloc name) me) in
    let ident lid = Mod.ident (Location.mknoloc lid) in
    List.fold_right
      (fun (scope : Laws_data.scope) body ->
        let application =
          List.fold_left
            (fun f (name, _) -> Mod.apply f (ident (Lident name)))
            (ident scope.scope_functor)
            scope.scope_params
        in
        let instance = module_ (Some scope.scope_instance) application in
        let functor_ =
          List.fold_right
            (fun (name, mty) body ->
              let param = Location.mknoloc (Some name) in
              Mod.functor_ (Named (param, mty, [])) body)
            scope.scope_params
            (Mod.structure (instance :: body))
        in
        [module_ None functor_])
      printed.law_scopes
      [Str.law ~loc:printed.law_loc (law_declaration printed)]

  (* Type check the parstree expression. *)
  let type_exported ld env exported =
    let structure = Ast_helper.Mod.structure exported in
    match
      Warnings.without_warnings (fun () -> !Typecore.type_module env structure)
    with
    | modl, _ -> modl
    | exception exn -> (
      match Location.error_of_exn exn with
      | Some (`Ok e) -> error ld env (Ill_typed_outside { exported; error = e })
      | Some `Already_displayed | None -> raise exn)

  (* Extract the exported law from the type checked version. *)
  let exported_law env (modl : module_expr) =
    match modl.mod_desc with
    | Tmod_structure str -> (
      (* The structure can contain other laws, in the module types of functor
         parameters. The exported law is the last law. *)
      match List.rev (Collect.collect env ~unit:None str) with
      | law :: _ -> Some law
      | [] -> None)
    | Tmod_ident _ | Tmod_functor _ | Tmod_apply _ | Tmod_apply_unit _
    | Tmod_constraint _ | Tmod_unpack _ | Tmod_typed_hole ->
      None

  (* Map back the enclosing scopes to their outside paths. *)
  let rename_scopes env context =
    List.fold_left
      (fun renaming sc ->
        List.fold_left
          (fun renaming id ->
            let name = Longident.Lident (Ident.name id) in
            match Env.find_module_by_name_lazy name env with
            | path, _ -> Subst.add_module id path renaming
            | exception Not_found -> renaming)
          renaming
          (Context.Scope.instance sc :: List.map fst (Context.Scope.params sc)))
      Subst.identity (Context.scopes context)

  (* Steps (1) to (4). Returns the expression of step (1), the typed law of
     step (3) with its environment, and the substitution of step (4). *)
  let retype ld env context (printed : Laws_data.law) =
    let exported = exported printed in
    match exported_law env (type_exported ld env exported) with
    | None -> Misc.fatal_error "Laws_export.Retype.retype: no exported law"
    | Some (_, env, retyped) ->
      exported, env, retyped, rename_scopes env context

  (* Checks that each functor parameter of the exported expression has the
     module type of the original parameter. Type checking the application of
     the functor only ensures that it is a subtype. A module type that has no
     path from the outside is printed by its name, and this name can mean a
     more specific module type on the outside. A test would then cover fewer
     arguments than the law that is written. *)
  let check_functor_params ld env ~exported context ~subst ~renaming =
    let included mty1 mty2 =
      ignore
        (Includemod.modtypes ~loc:ld.law_loc env ~mark:false
           ~modes:Includecore.All mty1 mty2
          : module_coercion)
    in
    List.iter
      (fun (parameter, (original : Typedtree.module_type)) ->
        let original =
          original.mty_type |> Subst.modtype Keep subst
          |> Subst.modtype Keep renaming
        in
        let retyped =
          Env.find_module (Subst.module_path renaming (Pident parameter)) env
        in
        match
          included retyped.md_type original;
          included original retyped.md_type
        with
        | () -> ()
        | exception (Includemod.Error _ as exn) -> (
          match Location.error_of_exn exn with
          | Some (`Ok report) ->
            error ld env
              (Different_functor_parameter_outside
                 { exported; parameter; error = report })
          | Some `Already_displayed | None -> raise exn))
      (List.concat_map Context.Scope.params (Context.scopes context))

  let check_exported_matches_original env ~exported
      (ld : Typedtree.law_declaration) (retyped : Typedtree.law_declaration)
      (rerooted : Types.law_declaration) =
    match
      Includecore.law_declarations ~loc:ld.law_loc env ld.law_name.txt
        retyped.law_law rerooted
    with
    | None -> ()
    | Some mismatch ->
      error ld env
        (Different_outside
           { exported; outside = retyped.law_law; inside = rerooted; mismatch })

  (* Checks that all identifiers can be exported successfully (i.e., are
     accessible outside of the original module). Type checking the exported law
     would also reject it, but with the less specific error "Unbound value".

     The values of the parameters and the instances of the scopes (e.g., [X.x]
     and [I.f]) are skipped. [env] does not bind these modules, only the
     exported expression does, so only type checking can look these values up.
     *)
  let check_exported ld env context (rerooted : Types.law_declaration) =
    let in_scope p =
      List.exists
        (fun sc ->
          let bound =
            Context.Scope.instance sc :: List.map fst (Context.Scope.params sc)
          in
          List.exists
            (fun id -> List.exists (Ident.same id) bound)
            (Path.heads p))
        (Context.scopes context)
    in
    let paths (law : Types.law_declaration) =
      List.concat_map Spec.paths (law.law_conclusion :: law.law_assumptions)
    in
    List.iter2
      (fun (_, p) ((Value : Spec.namespace), p') ->
        if not (in_scope p')
        then
          match Env.find_value p' env with
          | _ -> ()
          | exception Not_found -> error ld env (Not_exported p))
      (paths ld.law_law) (paths rerooted)

  (* A type variable of a parameter that is not generalized is a weak type
     variable, e.g., ['_weak1] in [x : '_weak1]. It stands for a single type
     that the rest of the file determines, not for every type, so a test must
     not choose it. [check_not_specialized] does not reject it, because it
     compares the types of the parameters up to the names of their type
     variables. *)
  let check_generalized env (ld : Typedtree.law_declaration) =
    List.iter
      (fun (param, ty) ->
        match
          List.filter
            (fun var -> get_level var <> Btype.generic_level)
            (Ctype.free_variables ty)
        with
        | [] -> ()
        | variables ->
          error ld env (Nongeneralizable_parameter { param; ty; variables }))
      ld.law_law.law_params

  (* The types of the parameters of [printed] are translated on their own and
     compared with the types that type checking the clauses gave them. *)
  let check_not_specialized env ~exported (printed : Laws_data.law)
      (retyped : Typedtree.law_declaration) =
    let written =
      Warnings.without_warnings @@ fun () ->
      Typetexp.TyVarEnv.with_local_scope @@ fun () ->
      Ctype.with_local_level_generalize ~before_generalize:ignore (fun () ->
          Typetexp.TyVarEnv.reset ();
          let types =
            List.map
              (fun (_, styp) ->
                (Typetexp.transl_simple_type env ~new_var_jkind:Sort
                   ~closed:false Mode.With_locality.Const.legacy styp)
                  .ctyp_type)
              printed.law_params
          in
          List.iter
            (fun var ->
              match get_desc var with
              | Tvar { jkind; _ } -> Jkind.default_to_scannable jkind
              | _ -> ())
            (Ctype.free_non_row_variables_of_list types);
          List.iter
            (fun ty ->
              ignore
                (Ctype.type_sort ~why:Jkind.History.Law_parameter
                   ~allow_mutation:true env ty))
            types;
          types)
    in
    Mode.With_locality.with_zap_scope (fun ~zap_scope ->
        List.iter (Ctype.remove_mode_and_jkind_variables ~zap_scope) written);
    let checked = List.map snd retyped.law_law.law_params in
    if not (Ctype.is_equal env true written checked)
    then error retyped env (Specialized { exported })

  (* Check that there are no unnamed type variables (e.g., from "_"). *)
  let check_named env (ld : Typedtree.law_declaration) =
    List.iter
      (fun (param, ty) ->
        List.iter
          (fun var ->
            match get_desc var with
            | Tvar { name = Some _; _ } -> ()
            | _ -> error ld env (Anonymous_type_variable { param }))
          (Ctype.free_non_row_variables_of_list [ty]))
      ld.law_law.law_params

  (* [isolated_type_checking_scope] ensures we do not disturb the rest of type
     checking *)
  let isolated_type_checking_scope f =
    let snapshot = Btype.snapshot () in
    let saved_types = Cmt_format.get_saved_types () in
    Fun.protect ~finally:(fun () ->
        Btype.backtrack snapshot;
        Cmt_format.set_saved_types saved_types)
    @@ fun () ->
    Typetexp.TyVarEnv.with_local_scope @@ fun () ->
    Ctype.with_local_level @@ fun () ->
    try f ()
    with Error _ as exn -> (
      match Location.error_of_exn exn with
      | Some (`Ok report) -> raise (Location.Error report)
      | Some `Already_displayed | None -> raise exn)

  let check env context ~subst ~law_env ld (printed : Laws_data.law) =
    isolated_type_checking_scope @@ fun () ->
    check_generalized law_env ld;
    let rerooted = Subst.law_declaration subst ld.law_law in
    check_exported ld env context rerooted;
    let exported, env, retyped, renaming = retype ld env context printed in
    check_functor_params ld env ~exported context ~subst ~renaming;
    let rerooted = Subst.law_declaration renaming rerooted in
    check_not_specialized env ~exported printed retyped;
    check_exported_matches_original env ~exported ld retyped rerooted;
    check_named law_env ld
end

type root =
  | Unit of
      { name : string;
        signature : Types.signature
      }
  | Toplevel of { signature : Types.signature }

let unit_env env id sg =
  let mode =
    Mode.With_regionality.disallow_right
      (Persistent_env.mode_pers_mod Mode.Staticity.Dynamic)
  in
  Env.add_module id Mp_present (Mty_signature sg) ~mode env

let export_law env context law_env ld =
  let subst = Context.subst context in
  let printed = Export.law context ~subst law_env ld in
  Retype.check env context ~subst ~law_env ld printed;
  printed

let export_laws env ~unit str =
  List.partition_map
    (fun (context, law_env, ld) ->
      match export_law env context law_env ld with
      | printed -> Left printed
      | exception ((Error _ | Location.Error _) as exn) -> Right exn)
    (Collect.collect env ~unit str)

let export ?loc ~initial_env root str =
  let unit, env =
    match root with
    | Unit { name; signature } ->
      let unit = global_ident name in
      Some unit, unit_env initial_env unit signature
    | Toplevel { signature } -> None, Env.add_signature signature initial_env
  in
  match export_laws env ~unit str with
  | laws, [] -> Laws_data.of_laws laws
  | _, exns ->
    let errors =
      List.filter_map
        (fun exn ->
          match Location.error_of_exn exn with
          | Some (`Ok error) -> Some error
          | Some `Already_displayed | None -> None)
        exns
    in
    let loc =
      match loc, errors with
      | Some loc, _ -> loc
      | None, error :: _ -> error.main.loc
      | None, [] -> Location.none
    in
    raise (Location.Error (Location.multiple_errors ~loc errors))

let report_error ~loc env { law; problem } =
  let name = law.law_name.txt in
  let errorf ?sub fmt =
    Location.errorf ~loc ?sub
      ("@[<v>@[The law %a@ cannot be exported for testing.@]@," ^^ fmt ^^ "@]")
      Style.inline_code name
  in
  let hint fmt = Location.msg ("@[@{<hint>Hint@}: " ^^ fmt ^^ "@]") in
  let pp_law ppf decl =
    !Oprint.out_sig_item ppf (Out_type.tree_of_law_declaration law.law_id decl)
  in
  let pp_exported ppf exported =
    Format_doc.fprintf ppf "It would be exported as the law:@;<1 2>@[<v>%a@]"
      (Format_doc.deprecated Pprintast.structure)
      exported
  in
  let pp_text = Format_doc.pp_print_text in
  match problem with
  | Not_exported path ->
    errorf "@[It refers to the value %a,@ which a test cannot access.@]"
      (Style.as_inline_code Printtyp.Doc.path)
      path
  | Nongeneralizable_parameter { param; ty; variables } ->
    Out_type.prepare_for_printing variables;
    Out_type.add_type_to_preparation ty;
    let pp_type = Style.as_inline_code Out_type.prepared_type_scheme in
    errorf
      "@[The type %a of its parameter %a@ contains the non-generalizable type \
       variable(s) %a.@]"
      pp_type ty Style.inline_code (Ident.name param)
      (Format_doc.pp_print_list
         ~pp_sep:(fun ppf () -> Format_doc.fprintf ppf ",@ ")
         pp_type)
      variables
  | Anonymous_type_variable { param } ->
    errorf
      ~sub:
        [ hint "Write out the type of %a without underscores %a."
            Style.inline_code (Ident.name param) Style.inline_code "_" ]
      "@[The type of its parameter %a@ contains an anonymous type variable.@]"
      Style.inline_code (Ident.name param)
  | Unprintable_kind { variable; kind; construct } ->
    let construct =
      match construct with
      | Kind_variable -> "a kind variable"
      | Addressable_kind -> "an addressable kind"
      | Boxed_kind -> "a boxed kind"
      | Kind_without_base -> "a kind without a base"
      | Kind_with_bound -> "a kind with a with-bound"
      | Kind_of_type -> "the kind of a type"
    in
    errorf
      "@[The kind %a of its type variable %a@ cannot be written in a test:@ it \
       contains %s.@]"
      (Style.as_inline_code !Oprint.out_jkind)
      kind Style.inline_code ("'" ^ variable) construct
  | Ill_typed_outside { exported; error } ->
    let pp_msg ppf (msg : Location.msg) = Format_doc.pp_doc ppf msg.txt in
    errorf "%a@,This exported law fails to type check:@;<1 2>@[<v>%a@]"
      pp_exported exported
      (Format_doc.pp_print_list pp_msg)
      (error.main :: error.sub)
  | Specialized { exported } ->
    errorf
      ~sub:[hint "Annotate the parameters with the specialized types."]
      "%a@,@[%a@]@,@[%a@]@;<1 2>%a" pp_exported exported pp_text
      "Tests use the parameter types verbatim to instantiate the parameters."
      pp_text
      "However, the clauses of the exported law specialize these types during \
       type checking. It becomes:"
      pp_law law.law_law
  | Different_outside { exported; outside; inside; mismatch } ->
    errorf
      "%a@,\
       The exported law type checks as:@;\
       <1 2>%a@,\
       @[<v 2>The exported law is not equivalent to the original law:%a@]"
      pp_exported exported pp_law outside
      (Includecore.report_law_mismatch env ~impl:outside ~intf:inside)
      mismatch
  | Different_functor_parameter_outside { exported; parameter; error } ->
    let pp_msg ppf (msg : Location.msg) = Format_doc.pp_doc ppf msg.txt in
    errorf
      "%a@,\
       @[The module type of the functor parameter %a@ is not equivalent to the \
       original module type:@]@;\
       <1 2>@[<v>%a@]"
      pp_exported exported Style.inline_code (Ident.name parameter)
      (Format_doc.pp_print_list pp_msg)
      (error.main :: error.sub)

let () =
  Location.register_error_of_exn (function
    | Error (loc, env, err) ->
      Some
        (Printtyp.wrap_printing_env ~error:true env (fun () ->
             report_error ~loc env err))
    | _ -> None)
