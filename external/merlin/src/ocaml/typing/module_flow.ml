(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*   Copyright 2026 Jane Street Group LLC                                 *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

open Typedtree
module Uid = Shape.Uid

type value_kind =
  | Struct
  | Functor

type ascription_kind =
  | Annotation
  | Parameter
  | Package
  | Interface

type type_reason =
  | Definition
  | Include
  | Include_functor
  | With
  | Subst
  | Strengthen

type t =
  { values : (Uid.t * value_kind * Location.t) list;
    bindings : (Uid.t * Uid.t) list;
    parameters : (Uid.t * Uid.t) list;
    bodies : (Uid.t * Uid.t) list;
    applications : (Uid.t * Uid.t * Uid.t option) list;
    fields : (Uid.t * string * Uid.t) list;
    projections : (Uid.t * Uid.t * string) list;
    includes : (Uid.t * Uid.t) list;
    ascriptions : (Uid.t * Uid.t option * Uid.t * ascription_kind) list;
    type_edges : (Uid.t * Uid.t * type_reason) list;
    type_ofs : (Uid.t * Uid.t) list;
    functor_types : (Uid.t * Uid.t option * Uid.t) list;
    sig_fields : (Uid.t * string * Uid.t) list;
    anonymous_types : (Uid.t * Location.t) list;
    binds : (Uid.t * Uid.t * Uid.t) list;
    removes : (Uid.t * string) list;
    alias_types : (Uid.t * Uid.t) list;
    unpacks : (Uid.t * Uid.t) list;
    type_projections : (Uid.t * Uid.t * string) list
  }

let empty =
  { values = [];
    bindings = [];
    parameters = [];
    bodies = [];
    applications = [];
    fields = [];
    projections = [];
    includes = [];
    ascriptions = [];
    type_edges = [];
    type_ofs = [];
    functor_types = [];
    sig_fields = [];
    anonymous_types = [];
    binds = [];
    removes = [];
    alias_types = [];
    unpacks = [];
    type_projections = []
  }

type state =
  { mutable facts : t;
    mutable iterator : Tast_iterator.iterator
  }

let add st f = st.facts <- f st.facts

let fresh () = Uid.mk ~current_unit:(Env.get_current_unit ())

let value st kind loc =
  let uid = fresh () in
  add st (fun t -> { t with values = (uid, kind, loc) :: t.values });
  uid

let anonymous_type st loc =
  let uid = fresh () in
  add st (fun t ->
      { t with anonymous_types = (uid, loc) :: t.anonymous_types });
  uid

let binding st name expr =
  add st (fun t -> { t with bindings = (name, expr) :: t.bindings })

let ascribe st ?inner node mty kind =
  add st (fun t ->
      { t with ascriptions = (node, inner, mty, kind) :: t.ascriptions })

let unpack st node mty =
  add st (fun t -> { t with unpacks = (node, mty) :: t.unpacks })

let type_edge st mty base reason =
  add st (fun t -> { t with type_edges = (mty, base, reason) :: t.type_edges })

let application st fn arg =
  let app = fresh () in
  add st (fun t ->
      { t with applications = (app, fn, arg) :: t.applications });
  app

let uid_of_module env path =
  match Env.find_module path env with
  | md -> Some md.Types.md_uid
  | exception Not_found -> None

let uid_of_modtype env path =
  match Env.find_modtype path env with
  | mtd -> Some mtd.Types.mtd_uid
  | exception Not_found -> None

let package_type env ty =
  match Types.get_desc (Ctype.expand_head env ty) with
  | Tpackage { pack_path; _ } -> uid_of_modtype env pack_path
  | _ -> None

let rec module_path st env (path : Path.t) =
  match path with
  | Pdot (prefix, name) ->
    let node = fresh () in
    let from = module_path st env prefix in
    add st (fun t ->
        { t with projections = (node, from, name) :: t.projections });
    node
  | Papply (fn, arg) ->
    let fn = module_path st env fn in
    application st fn (Some (module_path st env arg))
  | Pident _ | Pextra_ty _ -> (
    match uid_of_module env path with Some uid -> uid | None -> fresh ())

let rec declared_modtype env mty names =
  match names, Mtype.scrape env mty with
  | name :: rest, Types.Mty_signature sg ->
    List.find_map
      (fun (item : Types.signature_item) ->
        match item, rest with
        | Sig_modtype (id, decl, _), [] when Ident.name id = name ->
          Some decl.mtd_uid
        | Sig_module (id, _, md, _, _, _), _ :: _ when Ident.name id = name ->
          declared_modtype env md.md_type rest
        | _ -> None)
      sg
  | _ -> None

let rec lid_names : Longident.t -> string list option = function
  | Lident name -> Some [name]
  | Ldot (prefix, name) ->
    Option.map (fun names -> names @ [name.txt]) (lid_names prefix.txt)
  | Lapply _ -> None

let prefix_loc (item : structure_item) before =
  match before, List.rev before with
  | last :: _, first :: _ ->
    { first.str_loc with loc_end = last.str_loc.loc_end }
  | _ ->
    { item.str_loc with loc_end = item.str_loc.loc_start; loc_ghost = true }

let rec module_expr st (m : module_expr) =
  match m.mod_desc with
  | Tmod_ident (path, _) -> module_path st m.mod_env path
  | Tmod_structure str ->
    let v = value st Struct m.mod_loc in
    structure st v str;
    v
  | Tmod_functor (param, body, _) ->
    let fn = value st Functor m.mod_loc in
    (match param with
    | Named (id, _, mty, _) ->
      let param =
        match id with
        | Some id -> (
          match uid_of_module body.mod_env (Pident id) with
          | Some uid -> uid
          | None -> fresh ())
        | None -> fresh ()
      in
      add st (fun t -> { t with parameters = (fn, param) :: t.parameters });
      ascribe st param (module_type st mty) Parameter
    | Unit -> ());
    let body = module_expr st body in
    add st (fun t -> { t with bodies = (fn, body) :: t.bodies });
    fn
  | Tmod_apply (fn, arg, _, _, _) ->
    let fn = module_expr st fn in
    application st fn (Some (module_expr st arg))
  | Tmod_apply_unit (fn, _) -> application st (module_expr st fn) None
  | Tmod_constraint (inner, _, Tmodtype_implicit, _) -> module_expr st inner
  | Tmod_constraint (inner, _, Tmodtype_explicit (mty, _), _) ->
    let node = fresh () in
    let inner = module_expr st inner in
    ascribe st ~inner node (module_type st mty) Annotation;
    node
  | Tmod_unpack (e, _) ->
    st.iterator.expr st.iterator e;
    let node = fresh () in
    (match package_type e.exp_env e.exp_type with
    | Some mty -> unpack st node mty
    | None -> ());
    node
  | Tmod_typed_hole -> fresh ()

and module_binding st struct_ (mb : module_binding) =
  binding st mb.mb_uid (module_expr st mb.mb_expr);
  match mb.mb_name.txt with
  | Some name ->
    add st (fun t ->
        { t with fields = (struct_, name, mb.mb_uid) :: t.fields })
  | None -> ()

and structure st struct_ (str : structure) =
  let rec items before = function
    | [] -> ()
    | item :: rest ->
      (match item.str_desc with
      | Tstr_module mb -> module_binding st struct_ mb
      | Tstr_recmodule mbs -> List.iter (module_binding st struct_) mbs
      | Tstr_modtype mtd -> module_type_declaration st mtd
      | Tstr_include incl ->
        let included = module_expr st incl.incl_mod in
        let prefix () =
          Some (value st Struct (prefix_loc item before))
        in
        let included =
          match incl.incl_kind with
          | Tincl_structure -> included
          | Tincl_functor _ -> application st included (prefix ())
          | Tincl_gen_functor _ ->
            application st (application st included (prefix ())) None
        in
        add st (fun t ->
            { t with includes = (struct_, included) :: t.includes })
      | _ -> st.iterator.structure_item st.iterator item);
      items (item :: before) rest
  in
  items [] str.str_items

and module_type st (mty : module_type) =
  match mty.mty_desc with
  | Tmty_ident (path, _) -> (
    match uid_of_modtype mty.mty_env path with
    | Some uid -> uid
    | None -> anonymous_type st mty.mty_loc)
  | Tmty_signature sg ->
    let node = anonymous_type st mty.mty_loc in
    signature st node sg;
    node
  | Tmty_functor (param, result, _) ->
    let node = anonymous_type st mty.mty_loc in
    let param =
      match param with
      | Named (_, _, param, _) -> Some (module_type st param)
      | Unit -> None
    in
    let result = module_type st result in
    add st (fun t ->
        { t with functor_types = (node, param, result) :: t.functor_types });
    node
  | Tmty_with (base, constraints) ->
    let node = anonymous_type st mty.mty_loc in
    let destructive (_, _, c) =
      match c with
      | Twith_typesubst _ | Twith_modsubst _ | Twith_modtypesubst _
      | Twith_jkindsubst _ ->
        true
      | Twith_type _ | Twith_module _ | Twith_modtype _ | Twith_jkind _ ->
        false
    in
    let reason = if List.exists destructive constraints then Subst else With in
    let base_type = module_type st base in
    type_edge st node base_type reason;
    let removals = Hashtbl.create 1 in
    List.iter
      (with_constraint st ~node ~base_type ~removals mty.mty_env base)
      constraints;
    node
  | Tmty_typeof m ->
    let node = anonymous_type st mty.mty_loc in
    let of_ = module_expr st m in
    add st (fun t -> { t with type_ofs = (node, of_) :: t.type_ofs });
    node
  | Tmty_alias (path, _) ->
    let node = anonymous_type st mty.mty_loc in
    let target = module_path st mty.mty_env path in
    add st (fun t -> { t with alias_types = (node, target) :: t.alias_types });
    node
  | Tmty_strengthen (base, _, _) ->
    let node = anonymous_type st mty.mty_loc in
    type_edge st node (module_type st base) Strengthen;
    node

(* An example to illustrate what's going on here

   {[
     module type V = S with module A.B = P and module A.C := Q
   ]}

   - [base_type] is the module type being constrained: [S].
   - [node] is the module type [S with ...] denotes. Before any of its
     constraints, [node] is recorded as built on [base_type], so it
     starts out with every field of [S].
   - [removals] is shared by the constraints of one [with]. It is only
     used by destructive constraints; see [Twith_modsubst]. *)
and with_constraint st ~node ~base_type ~removals env base
    (_, (lid : Longident.t Location.loc), constr) =
  let sig_field sig_ name mty =
    add st (fun t -> { t with sig_fields = (sig_, name, mty) :: t.sig_fields })
  in
  let removes sig_ name =
    add st (fun t -> { t with removes = (sig_, name) :: t.removes })
  in
  match constr, lid_names lid.txt with
  | Twith_module (path, plid), Some names ->
    (* [with module A.B = P] only adds to what [node] inherits. [node]
       gets a field [A] of a fresh, partial type that declares just
       [B : module type of P]. The full type of [A] in [node] is this
       partial type together with the [A] that [base_type] declares. *)
    let rec declare sig_ = function
      | [] -> ()
      | [name] ->
        let field_type = anonymous_type st plid.loc in
        let of_ = module_path st env path in
        add st (fun t -> { t with type_ofs = (field_type, of_) :: t.type_ofs });
        sig_field sig_ name field_type
      | name :: rest ->
        let field_type = anonymous_type st lid.loc in
        sig_field sig_ name field_type;
        declare field_type rest
    in
    declare node names
  | Twith_modsubst _, Some names ->
    (* [with module A.B := P] takes [B] out of [A]. [node] removes [A]
       and declares a new [A], built on the type [base_type] gives [A],
       minus [B]. Non-projected paths, [with module N := P], are easier,
       [node] simply removes [N].

       [removals] remembers, for each prefix replaced so far, its new
       type and the type it replaced. That way, [A.B := P] and
       [A.C := Q] in the same [with] both remove from one new [A],
       instead of each building its own. *)
    let rec remove sig_ original prefix = function
      | [] -> ()
      | [name] -> removes sig_ name
      | name :: rest ->
        let prefix = name :: prefix in
        let field_type, original =
          match Hashtbl.find_opt removals prefix with
          | Some types -> types
          | None ->
            let original_field = anonymous_type st lid.loc in
            add st (fun t ->
                { t with
                  type_projections =
                    (original_field, original, name) :: t.type_projections
                });
            let field_type = anonymous_type st lid.loc in
            removes sig_ name;
            sig_field sig_ name field_type;
            type_edge st field_type original_field Subst;
            Hashtbl.add removals prefix (field_type, original_field);
            field_type, original_field
        in
        remove field_type original prefix rest
    in
    remove node base_type [] names
  | (Twith_modtype mty | Twith_modtypesubst mty), names -> (
    let bound = module_type st mty in
    match Option.bind names (declared_modtype base.mty_env base.mty_type) with
    | Some declared ->
      add st (fun t -> { t with binds = (node, declared, bound) :: t.binds })
    | None -> ())
  | ( ( Twith_type _ | Twith_typesubst _ | Twith_jkind _ | Twith_jkindsubst _
      | Twith_module _ | Twith_modsubst _ ),
      _ ) ->
    ()

and module_type_declaration st (mtd : module_type_declaration) =
  match mtd.mtd_type with
  | Some mty -> type_edge st mtd.mtd_uid (module_type st mty) Definition
  | None -> ()

and module_declaration st sig_ (md : module_declaration) =
  let mty = module_type st md.md_type in
  match md.md_name.txt with
  | Some name ->
    add st (fun t -> { t with sig_fields = (sig_, name, mty) :: t.sig_fields })
  | None -> ()

and signature st sig_ (sg : signature) =
  List.iter
    (fun item ->
      match item.sig_desc with
      | Tsig_module md -> module_declaration st sig_ md
      | Tsig_recmodule mds -> List.iter (module_declaration st sig_) mds
      | Tsig_modsubst ms ->
        binding st ms.ms_uid (module_path st item.sig_env ms.ms_manifest)
      | Tsig_modtype mtd | Tsig_modtypesubst mtd ->
        module_type_declaration st mtd
      | Tsig_include (incl, _) ->
        let reason =
          match incl.incl_kind with
          | Tincl_structure -> Include
          | Tincl_functor _ | Tincl_gen_functor _ -> Include_functor
        in
        type_edge st sig_ (module_type st incl.incl_mod) reason
      | Tsig_value _ | Tsig_type _ | Tsig_typesubst _ | Tsig_typext _
      | Tsig_exception _ | Tsig_open _ | Tsig_class _ | Tsig_class_type _
      | Tsig_attribute _ | Tsig_jkind _ ->
        ())
    sg.sig_items

let iterator st =
  let open Tast_iterator in
  let expr it e =
    match e.exp_desc with
    | Texp_letmodule (id, _, _, m, body) ->
      let node = module_expr st m in
      (match Option.bind id (fun id -> uid_of_module body.exp_env (Pident id))
       with
      | Some uid -> binding st uid node
      | None -> ());
      it.expr it body
    | Texp_pack m -> (
      let package = fresh () in
      let inner = module_expr st m in
      match package_type e.exp_env e.exp_type with
      | Some mty -> ascribe st ~inner package mty Package
      | None -> ())
    | _ -> default_iterator.expr it e
  in
  { default_iterator with
    expr;
    module_expr = (fun _ m -> ignore (module_expr st m));
    module_type = (fun _ mty -> ignore (module_type st mty))
  }

let reverse (t : t) =
  { values = List.rev t.values;
    bindings = List.rev t.bindings;
    parameters = List.rev t.parameters;
    bodies = List.rev t.bodies;
    applications = List.rev t.applications;
    fields = List.rev t.fields;
    projections = List.rev t.projections;
    includes = List.rev t.includes;
    ascriptions = List.rev t.ascriptions;
    type_edges = List.rev t.type_edges;
    type_ofs = List.rev t.type_ofs;
    functor_types = List.rev t.functor_types;
    sig_fields = List.rev t.sig_fields;
    anonymous_types = List.rev t.anonymous_types;
    binds = List.rev t.binds;
    removes = List.rev t.removes;
    alias_types = List.rev t.alias_types;
    unpacks = List.rev t.unpacks;
    type_projections = List.rev t.type_projections
  }

let of_binary_annots unit ~sourcefile (annots : Cmt_format.binary_annots) =
  let st =
    { facts = empty;
      iterator = Tast_iterator.default_iterator
    }
  in
  st.iterator <- iterator st;
  let whole =
    match sourcefile with
    | Some file -> Location.in_file file
    | None -> Location.none
  in
  let unit = Uid.of_compilation_unit_id unit in
  (match annots with
  | Implementation str ->
    let v = value st Struct whole in
    structure st v str;
    binding st unit v
  | Interface sg ->
    let sig_ = anonymous_type st whole in
    signature st sig_ sg;
    ascribe st unit sig_ Interface
  | Packed _ | Partial_implementation _ | Partial_interface _ | Functorize ->
    ());
  reverse st.facts
