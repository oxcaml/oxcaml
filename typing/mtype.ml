(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*             Xavier Leroy, projet Cristal, INRIA Rocquencourt           *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Operations on module types *)

open Asttypes
open Path
open Types

let freshen ~scope mty =
  Subst.modtype (Rescope scope) Subst.identity mty

(* Strengthen a type as far as possible without unfolding abbreviations,
  pushing strengthening into signatures and functors. Return None if we
  couldn't push it inwards (or eliminate it) and an Mty_strengthen node
  needs to be constructed instead.

  Generally, strengthening with a module M is *aliasable* M is guaranteed
  to be a "real" module (and thus can appear in Mty_alias) and is not
  aliasable if M can be a functor argument. Aliasable strengthening is
  shallow in the sense that we simply replace the types of any submodule
  N by `Mty_alias M.N`. Non-aliasable strengthening is deep since we can't
  form aliases to M or its submodules. Instead, we have to unfold the entire
  module type and strengthen all type definition which is expensive.

  The decision whether a particular strengthening operation is aliasable is
  made when we first introduce it (in Typemod). Strengthening with a functor
  argument remains non-aliasable even if we later substitute a "real" module
  for it. This ensures that strengthening commutes with substitution and
  that it is irrelevant when exactly a strengthening node is expanded.  *)
let rec reduce_strengthen_lazy ~aliasable mty p =
  let open Subst.Lazy in
  match mty with
    Mty_signature sg ->
      Some (Mty_signature(strengthen_lazy_sig ~aliasable sg p))

  | Mty_functor(Named (Some param, arg, marg), res, mres, st)
    when !Clflags.applicative_functors ->
      Some (Mty_functor(Named (Some param, arg, marg),
        strengthen_lazy ~aliasable:false res (Papply(p, Pident param)),
        mres, st))
  | Mty_functor(Named (None, arg, marg), res, mres, st)
    when !Clflags.applicative_functors ->
      let param = Ident.create_scoped ~scope:(Path.scope p) "Arg" in
      Some (Mty_functor(Named (Some param, arg, marg),
        strengthen_lazy ~aliasable:false res (Papply(p, Pident param)),
        mres, st))

  | Mty_strengthen (mty,q,Not_aliasable) when aliasable ->
      (* Normally, we have S/M/N = S/M. However, if the inner strengthening is
        not aliasable and the outer is, we have to strengthen types in S with M
        and modules with N as per the semantics of strengthening.  *)
      begin match reduce_strengthen_lazy ~aliasable:false mty q with
      | Some mty -> reduce_strengthen_lazy ~aliasable:true mty p
      | None -> None
      end
  | Mty_alias _ | Mty_functor _ | Mty_strengthen _ ->
      (* Strengthening aliases, generative functors and already strengthened
        types is a no-op. *)
      Some mty
  | Mty_ident _ -> None

(* Strengthen a type by pushing strengthening inward and/or constructing
    appropriate Mty_strengthen nodes. *)
and strengthen_lazy ~aliasable mty p =
  match reduce_strengthen_lazy ~aliasable mty p with
  | Some mty -> mty
  | None ->
      Subst.Lazy.Mty_strengthen (mty, p, Aliasability.aliasable aliasable)

and strengthen_lazy_sig' ~aliasable sg p =
  let open Subst.Lazy in
  match sg with
    [] -> []
  | (Sig_value(_, _, _) as sigelt) :: rem ->
      sigelt :: strengthen_lazy_sig' ~aliasable rem p
  | Sig_type(id, {type_kind=Type_abstract _}, _, _) :: rem
    when Btype.is_row_name (Ident.name id) ->
      strengthen_lazy_sig' ~aliasable rem p
  | Sig_type(id, decl, rs, vis) :: rem ->
      let strengthen_decl path decl =
        match decl.type_manifest, decl.type_private, decl.type_kind with
          Some _, Public, _ -> decl
        | Some _, Private, (Type_record _ | Type_record_unboxed_product _
                            | Type_variant _) ->
          decl
        | _ ->
            let manif =
              Some(Btype.newgenty(Tconstr(path,
                                          decl.type_params, ref Mnil))) in
            if Btype.type_kind_is_abstract decl then begin
              { decl with
                type_private = Public;
                type_manifest = manif;
                type_ikind =
                  Types.ikinds_todo
                    (Format_doc.asprintf "strengthen abstract path=%a"
                       Path.print path)
              }
            end else begin
              { decl with
                type_manifest = manif;
                type_ikind =
                  Types.ikinds_todo
                    (Format_doc.asprintf "strengthen manifest path=%a"
                       Path.print path)
              }
            end
      in
      let path = Pdot(p, Ident.name id) in
      let new_unboxed_version =
        Option.map (strengthen_decl (Path.unboxed_version path))
          decl.type_unboxed_version
      in
      let newdecl =
        strengthen_decl path
          {decl with type_unboxed_version = new_unboxed_version}
      in
      Sig_type(id, newdecl, rs, vis) ::
        strengthen_lazy_sig' ~aliasable rem p
  | (Sig_typext _ as sigelt) :: rem ->
      sigelt :: strengthen_lazy_sig' ~aliasable rem p
  | Sig_module(id, pres, md, rs, vis, ment) :: rem ->
      let str =
        strengthen_lazy_decl ~aliasable md (Pdot(p, Ident.name id))
      in
      Sig_module(id, pres, str, rs, vis, ment)
      :: strengthen_lazy_sig' ~aliasable rem p
  | Sig_modtype(id, decl, vis) :: rem ->
      let newdecl =
        match decl.mtd_type with
        | Some _ when not aliasable ->
            (* [not alisable] condition needed because of recursive modules.
               See [Typemod.check_recmodule_inclusion]. *)
            decl
        | _ ->
            {decl with mtd_type = Some(Mty_ident(Pdot(p,Ident.name id)))}
      in
      Sig_modtype(id, newdecl, vis) ::
      strengthen_lazy_sig' ~aliasable rem p
  | (Sig_class _ as sigelt) :: rem ->
      sigelt :: strengthen_lazy_sig' ~aliasable rem p
  | (Sig_class_type _ as sigelt) :: rem ->
      sigelt :: strengthen_lazy_sig' ~aliasable rem p
  | Sig_jkind(id, decl, vis) as sigelt :: rem ->
      let sigelt =
        match decl.jkind_manifest with
        | Some _ -> sigelt
        | None ->
          let manif =
            Some (Jkind.Const.of_path (Pdot(p, Ident.name id)))
          in
          let newdecl = { decl with jkind_manifest = manif } in
          Sig_jkind (id, newdecl, vis)
      in
      sigelt :: strengthen_lazy_sig' ~aliasable rem p

and strengthen_lazy_sig ~aliasable sg p =
  let sg = Subst.Lazy.force_signature_once sg in
  let sg = strengthen_lazy_sig' ~aliasable sg p in
  Subst.Lazy.of_value sg

and strengthen_lazy_decl ~aliasable md p =
  let open Subst.Lazy in
  match md.md_type with
  | Mty_alias _ -> md
  | _ when aliasable -> {md with md_type = Mty_alias p}
  | mty -> {md with md_type = strengthen_lazy ~aliasable mty p}

let strengthen ~aliasable mty p =
  let mty = strengthen_lazy ~aliasable (Subst.Lazy.of_modtype mty) p in
  Subst.Lazy.force_modtype mty

let strengthen_decl ~aliasable md p =
  let md = strengthen_lazy_decl ~aliasable (Subst.Lazy.of_module_decl md) p in
  Subst.Lazy.force_module_decl md

(* Perform one reduction on a module type, returning None is it couldn't be
  reduced. Possible reductions are unfolding type abbreviations, pushing
  strengthening inwards and, if aliases is true, resolving module aliases. *)
let rec reduce_lazy ~aliases env mty =
  let open Subst.Lazy in
  match mty with
    Mty_ident p ->
      begin try
        Some (Env.find_modtype_expansion_lazy p env)
      with Not_found ->
        None
      end
  | Mty_alias path when aliases ->
        begin try
          let mty = (Env.find_module_lazy path env).md_type in
          let normal_path = Env.normalize_instance_names_in_module_path path in
          let mty = strengthen_lazy ~aliasable:true mty normal_path in
          Some mty
        with Not_found ->
          (*Location.prerr_warning Location.none
            (Warnings.No_cmi_file (Path.name path));*)
          None
        end
  | Mty_strengthen (mty,p,a) ->
      let aliasable = Aliasability.is_aliasable a in
      begin match reduce_strengthen_lazy ~aliasable mty p with
      | Some mty -> Some mty
      | None ->
        begin match reduce_lazy ~aliases env mty with
        | Some mty -> Some (strengthen_lazy ~aliasable mty p)
        | None -> None
        end
      end
  | Mty_signature _ | Mty_functor _ | Mty_alias _ -> None

let rec scrape_lazy ~aliases env mty =
  match reduce_lazy ~aliases env mty with
  | Some mty -> scrape_lazy ~aliases env mty
  | None -> mty

let reduce_alias_lazy env mty = reduce_lazy ~aliases:true env mty

let reduce_lazy env mty = reduce_lazy ~aliases:false env mty

let reduce env mty =
  Subst.Lazy.of_modtype mty
  |> reduce_lazy env
  |> Option.map Subst.Lazy.force_modtype

(* Expand delayed strengthening *)

let rec expand_lazy env mty =
  let open Subst.Lazy in
  match mty with
  | Mty_strengthen _ ->
    begin match reduce_lazy env mty with
    | Some mty -> expand_lazy env mty
    | None -> mty
    end
  | _ -> mty

let expand env mty =
  Subst.Lazy.of_modtype mty
  |> expand_lazy env
  |> Subst.Lazy.force_modtype

(* Expand delayed strengthening up to the given paths. Note that if M.N is in
    paths then M must be in paths, too. This is guaranteed by expand_to below. *)

let rec expand_paths_lazy paths env =
  let open Subst.Lazy in
  function
    Mty_signature sg ->
      Mty_signature (expand_paths_lazy_sig paths env sg)
  | Mty_functor (param,res,mres,st) ->
      let param, env = match param with
        Unit -> Unit, env
      | Named (name,mty,mm) ->
          let mty = expand_paths_lazy paths env mty in
          let mode =
            Mode.(
              with_locality_as_regionality mm
              |> With_regionality.disallow_right)
          in
          let env = match name with
            | Some param when !Clflags.applicative_functors ->
                Env.add_module_lazy ~update_summary:false param Mp_present mty
                  ~mode env
            | Some _ | None -> env
          in
          Named (name, mty, mm), env
      in
      let res = expand_paths_lazy paths env res in
      Mty_functor (param,res,mres,st)
  | Mty_strengthen (_,p,_) as mty when Path.Set.mem p paths ->
      (* If the path we're strengthening with is in paths then we need to
          unfold the node. *)
      begin match reduce_lazy env mty with
      | Some mty -> expand_paths_lazy paths env mty
      | None -> assert false
          (* This shouldn't be able to happen because for
            `with module M.N := X`, `paths` will only contain M but not M.N
            and M's type can't be abstract. *)
      end
  | Mty_strengthen (mty,p,a) ->
      (* If the path we're strengthening with isn't in paths then we can
          can just unfold the strengthened type but keep the Mty_strengthen
          node. *)
      let mty = expand_paths_lazy paths env mty in
      Mty_strengthen (mty,p,a)
  | Mty_ident _ | Mty_alias _ as mty ->
      mty

and expand_paths_lazy_sig paths env sg =
  let open Subst.Lazy in
  force_signature_once sg
  |> expand_paths_lazy_sig_items paths env
  |> of_value

and expand_paths_lazy_sig_items paths env sg =
  let open Subst.Lazy in
  let expand_item env = function
    | Sig_module (id,pres,md,rs,vis,ment) ->
        let md = { md with md_type = expand_paths_lazy paths env md.md_type }
        in
        let env =
          Env.add_module_declaration_lazy ~update_summary:false
            ~ment id pres md env
        in
        env, Sig_module (id,pres,md,rs,vis,ment)
      | Sig_modtype (id,mtd,vis) ->
          let mt = Option.map (expand_paths_lazy paths env) mtd.mtd_type in
          let mtd = { mtd with mtd_type = mt } in
          let env = Env.add_modtype_lazy ~update_summary:false id mtd env in
          env, Sig_modtype (id,mtd,vis)
      | Sig_value _ | Sig_type _ | Sig_typext _ | Sig_class _
      | Sig_class_type _ | Sig_jkind _ as item ->
          env, item
  in
  List.fold_left_map expand_item env sg |> snd

let expand_to env sg paths =
  let rec add_paths paths = function
    | Pdot (p,_) -> add_paths (Path.Set.add p paths) p
    | _ -> paths
  in
  let paths = List.fold_left add_paths Path.Set.empty paths in
  Subst.Lazy.of_signature sg
  |> expand_paths_lazy_sig paths env
  |> Subst.Lazy.force_signature

let rec sig_make_manifest sg =
  match sg with
    [] -> []
  | (Sig_value _ | Sig_class _ | Sig_class_type _) as t :: rem ->
    t :: sig_make_manifest rem
  | Sig_type (id,decl,rs,vis) :: rem ->
    let decl_make_manifest path decl =
      match decl.type_manifest, decl.type_private, decl.type_kind with
        Some _, Public, _ -> decl
      | Some _, Private,
        (Type_record _ | Type_record_unboxed_product _ | Type_variant _) -> decl
      | _ ->
        let manif =
          Some (Btype.newgenty(Tconstr(path, decl.type_params, ref Mnil)))
        in
        match decl.type_kind with
        | Type_abstract _ ->
          { decl with type_private = Public; type_manifest = manif }
        | (Type_record _ | Type_record_unboxed_product _ | Type_variant _
          | Type_open) ->
          { decl with type_manifest = manif }
    in
    let path = Pident id in
    let new_unboxed_version =
      Option.map (decl_make_manifest (Path.unboxed_version path))
        decl.type_unboxed_version
    in
    let newdecl =
      decl_make_manifest path
        {decl with type_unboxed_version = new_unboxed_version}
    in
    Sig_type(Ident.rename id, newdecl, rs, vis) :: sig_make_manifest rem
  | Sig_typext _ as sigelt :: rem ->
    sigelt :: sig_make_manifest rem
  | Sig_module(id, pres, md, rs, vis, ment) :: rem ->
    let md =
      match md.md_type with
      | Mty_alias _ -> md
      | _ -> {md with md_type = Mty_alias (Pident id)}
    in
    Sig_module(Ident.rename id, pres, md, rs, vis, ment)
    :: sig_make_manifest rem
  | Sig_modtype(id, decl, vis) :: rem ->
    let newdecl =
      {decl with mtd_type =
                   match decl.mtd_type with
                   | None -> Some (Mty_ident (Pident id))
                   | Some _ -> decl.mtd_type }
    in
    Sig_modtype(Ident.rename id, newdecl, vis) :: sig_make_manifest rem
  | Sig_jkind (id, decl, vis) as sigelt :: rem ->
    let sigelt =
      match decl.jkind_manifest with
      | Some _ -> sigelt
      | None ->
        let manifest = Jkind.Const.of_path (Pident id) in
        let newdecl = { decl with jkind_manifest = Some manifest } in
        Sig_jkind (Ident.rename id, newdecl, vis)
    in
    sigelt :: sig_make_manifest rem

let rec make_aliases_absent ~aliased pres mty =
  (* aliased=true means that mty is subject to aliasable strengthening
    and thus any module we encounter in it will be an alias (we don't need to
    know of what) and thus absent. This is purely an optimisation over
    expanding Mty_strengthen nodes. *)
  match mty with
  | Mty_alias _ -> Mp_absent, mty
  | Mty_signature sg ->
      let make_item = function
        | Sig_module(id, pres, md, rs, priv, ment) ->
          let pres, md = if aliased
            then Mp_absent, md
            else
              let pres, md_type =
                make_aliases_absent ~aliased:false pres md.md_type
              in
              pres, { md with md_type }
          in
          Sig_module(id, pres, md, rs, priv, ment)
        | Sig_value _ | Sig_type _ | Sig_typext _ | Sig_modtype _
        | Sig_class _ | Sig_class_type _ | Sig_jkind _ as item ->
          item
      in
      pres, Mty_signature(List.map make_item sg)
  | Mty_functor(arg, res, mres, st) ->
      let _, res = make_aliases_absent ~aliased:false Mp_present res in
      pres, Mty_functor(arg, res, mres, st)
  | Mty_ident _ ->
      pres, mty
  | Mty_strengthen (mty,p,a) ->
      let aliased = aliased || Aliasability.is_aliasable a in
      let pres, res = make_aliases_absent ~aliased pres mty in
      pres, Mty_strengthen (res,p,a)

let scrape_for_type_of env pres mty =
  let rec loop env outer = function
    | Mty_alias path -> begin
        try
          let md = Env.find_module path env in
          let mty = strengthen ~aliasable:false md.md_type path in
          loop env mty mty
        with Not_found -> outer
      end
    | Mty_strengthen (inner,_,_) -> loop env outer inner
    | Mty_ident _ | Mty_signature _ | Mty_functor _ -> outer
  in
  make_aliases_absent ~aliased:false pres (loop env mty mty)

(* Expand manifest module type names at the top of the given module type *)

let scrape_alias_lazy env mty = scrape_lazy ~aliases:true env mty

(* Non-lazy version of scrape_alias *)
let scrape_alias env mty =
  Subst.Lazy.of_modtype mty
  |> scrape_alias_lazy env
  |> Subst.Lazy.force_modtype

let scrape_lazy env mty = scrape_lazy ~aliases:false env mty

let scrape env mty =
  match mty with
    Mty_ident _ | Mty_strengthen _ ->
      Subst.Lazy.force_modtype (scrape_lazy env (Subst.Lazy.of_modtype mty))
  | _ -> mty

let () =
  Out_type.expand_module_type := expand ;
  Env.scrape_alias := scrape_alias_lazy

let find_type_of_module ~strengthen ~aliasable env path =
  if strengthen then
    let md = Env.find_module_lazy path env in
    let mty = strengthen_lazy ~aliasable md.md_type path in
    Subst.Lazy.force_modtype mty
  else
    (Env.find_module path env).md_type

(* In nondep_supertype, env is only used for the type it assigns to id.
   Hence there is no need to keep env up-to-date by adding the bindings
   traversed. *)

type variance = Co | Contra | Strict

(* -pure-functor-args: the result of an impure functor must not apply
   functors to its own modules, since applying the functor in a path [F(A)]
   would turn [G(N)] into [G(F(A).N)], with the impure [F(A)] in a functor
   argument. *)

(* [own] with the modules bound in [sg]. *)
let add_own_modules own sg =
  List.fold_left (fun own -> function
      | Sig_module (id, _, _, _, _, _) -> id :: own
      | _ -> own)
    own sg

(* The first path in [mty] that applies a functor to a module bound in [mty]
   (or in [own]), looking inside module type names. Modules bound in the
   definitions of module types, in functor parameters and in the results of
   generative functors don't count: modules of those types have their own
   names. *)
let find_own_application env ?(own = []) ?(bind = true) mty =
  let exception Found of Path.t in
  let check_path own p =
    let rec go (q : Path.t) =
      match q with
      | Pident _ -> ()
      | Pdot (q, _) | Pextra_ty (q, _) -> go q
      | Papply (f, a) ->
          if Path.exists_free own a then raise (Found q);
          go f;
          go a
    in
    if own <> [] then go p
  in
  let check_item_paths own item =
    with_type_mark (fun mark ->
      let super = Btype.type_iterators mark in
      let it =
        { super with
          Btype.it_path = check_path own;
          it_module_type = (fun _ _ -> ());
          it_modtype_declaration = (fun _ _ -> ()) }
      in
      it.Btype.it_signature_item it item)
  in
  let rec walk ~bind locals own (mty : module_type) =
    match mty with
    | Mty_ident p ->
        check_path own p;
        let expansion =
          match p with
          | Pident id
            when List.exists (fun (id', _) -> Ident.same id id') locals ->
              Some (snd (List.find (fun (id', _) -> Ident.same id id')
                           locals))
          | _ ->
              try Some (Env.find_modtype_expansion p env)
              with Not_found -> None
        in
        Option.iter (walk ~bind locals own) expansion
    | Mty_alias p -> check_path own p
    | Mty_strengthen (m, p, _) -> check_path own p; walk ~bind locals own m
    | Mty_functor (Unit, res, _, _) ->
        (* [F()] is never a path: the result's modules are reached through
           the name it is bound to. *)
        walk ~bind:false locals own res
    | Mty_functor (Named (_, arg, _), res, _, _) ->
        walk ~bind:false locals own arg;
        walk ~bind locals own res
    | Mty_signature sg ->
        let own =
          if not bind then own else add_own_modules own sg
        in
        ignore
          (List.fold_left (fun locals item ->
               match item with
               | Sig_module (_, _, md, _, _, _) ->
                   walk ~bind locals own md.md_type; locals
               | Sig_modtype (id, { mtd_type = Some d; _ }, _) ->
                   walk ~bind:false locals own d; (id, d) :: locals
               | Sig_modtype (_, { mtd_type = None; _ }, _) -> locals
               | item -> check_item_paths own item; locals)
             locals sg)
  in
  match walk ~bind [] own mty with
  | () -> None
  | exception Found p -> Some p

(* While [remove_own_applications] runs, [nondep_*] also remove these
   paths. *)
let removing_own_applications = ref false
let binding_own_modules = ref true
let own_module_idents : Ident.t list ref = ref []
(* The module types defined in the result (or in signatures in it). *)
let own_modtype_idents : Ident.t list ref = ref []

(* The items being cleaned, innermost first, and the first that failed. *)
let own_item_stack : string list ref = ref []
let own_failed_item : string list option ref = ref None

(* [!own_module_idents], for lookups. *)
let own_module_set : (Ident.t, unit) Hashtbl.t = Hashtbl.create 64

let is_own_module id = Hashtbl.mem own_module_set id

let rec mentions_own_module : Path.t -> bool = function
  | Pident id -> is_own_module id
  | Pdot (p, _) | Pextra_ty (p, _) -> mentions_own_module p
  | Papply (f, a) -> mentions_own_module f || mentions_own_module a

let add_own_module_idents ids =
  List.iter (fun id ->
      if not (is_own_module id) then begin
        Hashtbl.replace own_module_set id ();
        own_module_idents := id :: !own_module_idents
      end)
    ids

let reset_own_module_idents ids =
  Hashtbl.reset own_module_set;
  own_module_idents := [];
  add_own_module_idents (List.rev ids)

let applies_own_module (p : Path.t) =
  !removing_own_applications
  &&
  let rec go : Path.t -> bool = function
    | Pident _ -> false
    | Pdot (p, _) | Pextra_ty (p, _) -> go p
    | Papply (f, a) -> mentions_own_module a || go f || go a
  in
  go p

let () = Ctype.nondep_extra_bad_path := applies_own_module

(* The types of the result already cleaned whose definitions were exactly a
   removed path: [(G(N).t, V.t)] for [type t = G(N).t] in an earlier own
   module [V] (e.g. [module V = G (N)]). Later occurrences of [G(N).t] become
   [V.t] instead of being removed, so that the result stays consistent: for
   instance, [include V] gives [type t = V.t], not a new abstract type. The
   paths are relative to the signature being cleaned; the first type found
   for a path is used. *)
let own_type_replacements : (Path.t * Path.t) list ref = ref []

(* The number of types or module types that cleaning can still add (each
   addition retries an item). *)
let synth_budget = ref 0

(* The same for module type paths (in package types). *)
let own_modtype_replacements : (Path.t * Path.t) list ref = ref []

(* The module whose signature [nondep_sig] cleans next, if any. *)
let own_module_being_cleaned : Ident.t option ref = ref None

(* Modules of the result defined, in the functor body, as module paths
   outside it ([module X = P] for a parameter [P], or [module W = M (P)] for
   a pure [M]), by their names from the result's root. They are the same
   modules, so [G(X)] can be replaced with [G(P)]. *)
let own_module_copies : (string list * Path.t) list ref = ref []

(* The names of the own modules from the result's root, and of the
   signature being cleaned ([None] if it is not reached by names, e.g. in a
   functor result). *)
let own_module_names : (Ident.t, string list) Hashtbl.t = Hashtbl.create 64
let current_names : string list option ref = ref None

let resolve_own_copies (p : Path.t) =
  if !own_module_copies = [] then p
  else
    let rec names (q : Path.t) =
      match q with
      | Pident id -> Hashtbl.find_opt own_module_names id
      | Pdot (q, s) -> Option.map (fun n -> n @ [s]) (names q)
      | Papply _ | Pextra_ty _ -> None
    in
    (* A module inside a copy is the same module inside its path. *)
    let copy q =
      match names q with
      | None -> None
      | Some n ->
          let rec find prefix rest =
            match List.assoc_opt (List.rev prefix) !own_module_copies with
            | Some p ->
                Some (List.fold_left (fun p s -> Path.Pdot (p, s)) p rest)
            | None ->
                match prefix with
                | [] -> None
                | s :: prefix -> find prefix (s :: rest)
          in
          find (List.rev n) []
    in
    let rec subst (q : Path.t) : Path.t =
      match copy q with
      | Some p -> p
      | None ->
          match q with
          | Pident _ -> q
          | Pdot (q, s) ->
              let q' = subst q in
              Pdot (q', Subst.item_name_in_prefix ~old_prefix:q
                          ~new_prefix:q' s)
          | Papply (f, a) -> Papply (subst f, subst a)
          | Pextra_ty (q, e) -> Pextra_ty (subst q, e)
    in
    subst p

(* [p] (a type or module path applying functors to own modules) with the
   copies replaced, if that removes those applications. *)
let replace_own_copies p =
  let p' = resolve_own_copies p in
  if p' != p && not (applies_own_module p') then Some p' else None

(* Types being cleaned again, which must not be replaced by themselves. *)
let excluded_replacement_targets : Ident.t list ref = ref []

let rec replace_own_application (p : Path.t) =
  if not !removing_own_applications then None
  else
    match replace_own_copies p with
    | Some _ as res -> res
    | None ->
    (* The unboxed version (or inline records) of a replaced type is that of
       its replacement. *)
    match p with
    | Pextra_ty (q, e) ->
        Option.map (fun r -> Path.Pextra_ty (r, e)) (replace_own_application q)
    | _ ->
        List.find_map
          (fun (p0, (p' : Path.t)) ->
             if Path.same p0 p
             && (match p' with
                 | Pident id ->
                     not (List.exists (Ident.same id)
                            !excluded_replacement_targets)
                 | _ -> true)
             then Some p' else None)
          !own_type_replacements

(* The type paths replaced while cleaning the current item, and those that
   have an item of their own in the signature being cleaned (see
   [nondep_sig_item_synth]). *)
(* The paths removed (replaced or given an item of their own) in the
   signature being cleaned and its submodules ([true] for module type
   paths), and those that have an item in it (see [nondep_sig]). *)
let subtree_paths : (Path.t * bool) list ref = ref []
let paths_with_items : Path.t list ref = ref []

let note_removed_path p is_modtype =
  if not (List.exists (fun (p', m) -> m = is_modtype && Path.same p p')
            !subtree_paths)
  then subtree_paths := (p, is_modtype) :: !subtree_paths
(* The names of the items of the signature being cleaned: generated items
   must not shadow them (e.g. [G(N).t] for [N] a copy of a parameter [N] has
   the same name as [G(N).t] for the parameter). *)
let sig_item_names : string list ref = ref []

(* Generated items are named after the path they stand for, with module
   aliases expanded, so that an interface and its implementation agree on
   the name whether or not they refer to the module through an alias. *)
let item_name env p =
  let p = try Env.normalize_type_path None env p with Not_found -> p in
  Path.name p

let fresh_item_name name =
  if List.mem name !sig_item_names then None
  else begin
    sig_item_names := name :: !sig_item_names;
    Some name
  end

let () =
  Ctype.nondep_replace_path :=
    fun p ->
      match replace_own_application p with
      | Some r as res ->
          (* Items are for base types: [t#] comes with [t]. *)
          let rec base (p : Path.t) (r : Path.t) =
            match p, r with
            | Pextra_ty (p, _), Pextra_ty (r, _) -> base p r
            | Pextra_ty _, _ | _, Pextra_ty _ -> None
            | _ -> Some (p, r)
          in
          begin match base p r with
          | Some (p, _) -> note_removed_path p false
          | None -> ()
          end;
          res
      | None -> None

let replace_own_modtype p =
  if not !removing_own_applications then None
  else
    match replace_own_copies p with
    | Some _ as res -> res
    | None ->
        List.find_map
          (fun (p0, p') -> if Path.same p0 p then Some p' else None)
          !own_modtype_replacements

let note_modtype_replacement p =
  match replace_own_modtype p with
  | Some _ as res -> note_removed_path p true; res
  | None -> None

let () = Ctype.nondep_replace_modtype_path := note_modtype_replacement

let record_own_type_replacement id (decl : type_declaration) =
  if !removing_own_applications && !binding_own_modules then
    match decl.type_manifest, decl.type_private with
    | Some ty, Public ->
        begin match get_desc ty with
        | Tconstr (p, args, _)
          when applies_own_module p
               && Option.is_none (replace_own_application p)
               && List.length args = List.length decl.type_params
               && List.for_all2 eq_type args decl.type_params
               && List.for_all Btype.is_Tvar decl.type_params
               && List.length
                    (List.sort_uniq Int.compare
                       (List.map get_id decl.type_params))
                  = List.length decl.type_params ->
            own_type_replacements :=
              (p, Path.Pident id) :: !own_type_replacements
        | _ -> ()
        end
    | _ -> ()

(* Replacements found in the signature of module [md] (binding [bound]) are
   valid after it, through [md]. *)
let reroot_own_type_replacements md bound new_ =
  let rec reroot (p : Path.t) : Path.t =
    match p with
    | Pident id when List.exists (Ident.same id) bound ->
        Pdot (Pident md, Ident.name id)
    | Pident _ -> p
    | Pdot (p, s) -> Pdot (reroot p, s)
    | Papply (f, a) -> Papply (reroot f, reroot a)
    | Pextra_ty (p, e) -> Pextra_ty (reroot p, e)
  in
  List.map (fun (p, p') -> reroot p, reroot p') new_

(* Replacements found in a functor result are not valid outside it. *)
let in_functor f =
  let saved = !own_type_replacements in
  let saved_modtypes = !own_modtype_replacements in
  let saved_names = !current_names in
  own_module_being_cleaned := None;
  current_names := None;
  Misc.try_finally f ~always:(fun () ->
    own_type_replacements := saved;
    own_modtype_replacements := saved_modtypes;
    current_names := saved_names)

let () =
  Env.own_application_in_result :=
    fun env mty -> find_own_application env mty

let without_binding_own_modules f =
  let saved = !binding_own_modules in
  binding_own_modules := false;
  Misc.try_finally f ~always:(fun () -> binding_own_modules := saved)

let with_own_item ?kind name f =
  let saved = !own_item_stack in
  own_item_stack := name :: saved;
  match f () with
  | res -> own_item_stack := saved; res
  | exception (Ctype.Nondep_cannot_erase _ as exn) ->
      if Option.is_none !own_failed_item then begin
        let names = List.rev !own_item_stack in
        own_failed_item :=
          Some (match kind with
              | None -> names
              | Some k -> [k ^ " " ^ String.concat "." names])
      end;
      own_item_stack := saved;
      raise exn

let rec nondep_mty_with_presence env va ids pres mty =
  match expand env mty with
    Mty_ident p ->
      begin match Ctype.nondep_find_free ids p with
      | Some _ when Option.is_some (replace_own_modtype p) ->
          (* A copy of an outside module type, or one the result defines *)
          pres, Mty_ident (Option.get (note_modtype_replacement p))
      | Some id ->
          let expansion =
            try Env.find_modtype_expansion p env
            with Not_found ->
              raise (Ctype.Nondep_cannot_erase id)
          in
          nondep_mty_with_presence env va ids pres expansion
      | None when !removing_own_applications
                  && not !binding_own_modules
                  && (match p with
                      | Pident id ->
                          List.exists (Ident.same id) !own_modtype_idents
                      | _ -> mentions_own_module p) ->
          (* A module type of the result, cleaned itself: modules of this
             type have their own names. *)
          pres, mty
      | None when !removing_own_applications ->
          (* Look inside module type names, expanding them only if needed. *)
          begin match Env.find_modtype_expansion p env with
          | expansion ->
              if Option.is_some
                   (find_own_application env ~own:!own_module_idents
                      ~bind:!binding_own_modules expansion)
              then nondep_mty_with_presence env va ids pres expansion
              else pres, mty
          | exception Not_found -> pres, mty
          end
      | None -> pres, mty
      end
  | Mty_alias p ->
      begin match Ctype.nondep_find_free ids p with
      | Some id ->
          let expansion =
            try Env.find_module p env
            with Not_found ->
              raise (Ctype.Nondep_cannot_erase id)
          in
          nondep_mty_with_presence env va ids Mp_present expansion.md_type
      | None -> pres, mty
      end
  | Mty_signature sg ->
      let mty = Mty_signature(nondep_sig env va ids sg) in
      pres, mty
  | Mty_functor(Unit, res, mres, st) ->
      in_functor (fun () ->
        let res =
          without_binding_own_modules (fun () -> nondep_mty env va ids res)
        in
        pres, Mty_functor(Unit, res, mres, st))
  | Mty_functor(Named (param, arg, marg), res, mres, st) ->
      in_functor @@ fun () ->
      let var_inv =
        match va with Co -> Contra | Contra -> Co | Strict -> Strict in
      let mode =
        Mode.(
          with_locality_as_regionality marg
          |> With_regionality.disallow_right)
      in
      let res_env =
        match param with
        | None -> env
        | Some param -> Env.add_module ~arg:true param Mp_present arg ~mode env
      in
      let mty =
        Mty_functor(Named (param,
                           without_binding_own_modules (fun () ->
                             with_own_item
                               (match param with
                                | Some id -> "(" ^ Ident.name id ^ ")"
                                | None -> "(_)")
                               (fun () -> nondep_mty env var_inv ids arg)),
                           marg),
                    nondep_mty res_env va ids res, mres, st)
      in
      pres, mty
  | Mty_strengthen (mty,p,a) ->
      (* If we end up strengthening an abstract type with a dependent module,
        just drop the strengthening. *)
      let pres,mty = nondep_mty_with_presence env va ids pres mty
      in
      let mty =
        if Ctype.nondep_exists_free ids p then
          match
            if ids = [] && !removing_own_applications
            then replace_own_copies p else None
          with
          | Some p ->
              strengthen ~aliasable:(Aliasability.is_aliasable a) mty p
          | None -> mty
        else strengthen ~aliasable:(Aliasability.is_aliasable a) mty p
      in
      pres,mty

and nondep_mty env va ids mty =
  snd (nondep_mty_with_presence env va ids Mp_present mty)

and nondep_sig_item env va ids item =
  if not !removing_own_applications then nondep_sig_item_aux env va ids item
  else
    let kind =
      match item with
      | Sig_value _ -> "val"
      | Sig_type _ -> "type"
      | Sig_typext _ -> "extension constructor"
      | Sig_module _ -> "module"
      | Sig_modtype _ -> "module type"
      | Sig_class _ -> "class"
      | Sig_class_type _ -> "class type"
      | Sig_jkind _ -> "kind_abbrev_"
    in
    with_own_item ~kind (Ident.name (signature_item_id item))
      (fun () -> nondep_sig_item_aux env va ids item)

and nondep_sig_item_aux env va ids = function
  | Sig_value(id, d, vis) ->
      Sig_value(id,
                {d with val_type = Ctype.nondep_type env ids d.val_type},
                vis)
  | Sig_type(id, d, rs, vis) ->
      let d' = Ctype.nondep_type_decl env ids (va = Co) d in
      record_own_type_replacement id d;
      Sig_type(id, d', rs, vis)
  | Sig_typext(id, ext, es, vis) ->
      Sig_typext(id, Ctype.nondep_extension_constructor env ids ext, es, vis)
  | Sig_module(id, pres, md, rs, vis, ment) ->
      own_module_being_cleaned := Some id;
      let saved_names = !current_names in
      current_names :=
        Option.map (fun n -> n @ [Ident.name id]) saved_names;
      let pres, mty =
        Misc.try_finally
          ~always:(fun () -> current_names := saved_names)
          (fun () -> nondep_mty_with_presence env va ids pres md.md_type)
      in
      own_module_being_cleaned := None;
      Sig_module(id, pres, {md with md_type = mty}, rs, vis, ment)
  | Sig_modtype(id, d, vis) ->
      let d =
        try nondep_modtype_decl env ids d
        with Ctype.Nondep_cannot_erase _
          when !removing_own_applications && va = Co ->
          (* An abstract module type is a supertype of any definition. *)
          own_failed_item := None;
          { d with mtd_type = None }
      in
      Sig_modtype(id, d, vis)
  | Sig_class(id, d, rs, vis) ->
      Sig_class(id, Ctype.nondep_class_declaration env ids d, rs, vis)
  | Sig_class_type(id, d, rs, vis) ->
      Sig_class_type(id, Ctype.nondep_cltype_declaration env ids d, rs, vis)
  | Sig_jkind (id, d, vis) ->
      Sig_jkind (id, Ctype.nondep_jkind_declaration env ids d, vis)

and nondep_sig env va ids sg =
  let scope = Ctype.create_scope () in
  let sg, env = Env.enter_signature ~scope sg env in
  if !removing_own_applications then
    List.iter (function
        | Sig_modtype (id, _, _) ->
            own_modtype_idents := id :: !own_modtype_idents
        | _ -> ())
      sg;
  if !removing_own_applications && !binding_own_modules then begin
    add_own_module_idents (add_own_modules [] sg);
    match !current_names with
    | None -> ()
    | Some n ->
        List.iter (function
            | Sig_module (id, _, _, _, _, _) when is_own_module id ->
                Hashtbl.replace own_module_names id (n @ [Ident.name id])
            | _ -> ())
          sg
  end;
  let md = !own_module_being_cleaned in
  own_module_being_cleaned := None;
  let saved = !own_type_replacements in
  let saved_modtypes = !own_modtype_replacements in
  let saved_with_items = !paths_with_items in
  let saved_names = !sig_item_names in
  let saved_subtree = !subtree_paths in
  subtree_paths := [];
  paths_with_items := [];
  sig_item_names := List.map (fun it -> Ident.name (signature_item_id it)) sg;

  let sg' =
    try
      Misc.try_finally
        ~always:(fun () ->
          paths_with_items := saved_with_items;
          sig_item_names := saved_names)
        (fun () ->
           let sg' = List.concat_map (nondep_sig_item_synth env va ids) sg in
           sg' @ removed_path_items env va ids)
    with exn ->
      (* Replacements of a failed attempt don't apply outside it. *)
      own_type_replacements := saved;
      own_modtype_replacements := saved_modtypes;
      subtree_paths := saved_subtree;
      raise exn
  in
  let removed = !subtree_paths in
  subtree_paths := saved_subtree;
  begin match md with
  | Some md when !removing_own_applications && !binding_own_modules ->
      (* The replacements added to the front of [l] since [saved]. *)
      let added saved l =
        let n = List.length l - List.length saved in
        List.filteri (fun i _ -> i < n) l
      in
      let bound = List.map signature_item_id sg' in
      own_type_replacements :=
        reroot_own_type_replacements md bound
          (added saved !own_type_replacements)
        @ saved;
      own_modtype_replacements :=
        reroot_own_type_replacements md bound
          (added saved_modtypes !own_modtype_replacements)
        @ saved_modtypes;
      (* The paths removed here are removed in the enclosing signature
         too. *)
      List.iter (fun (p, m) ->
          match reroot_own_type_replacements md bound [ (p, p) ] with
          | [ (p, _) ] -> note_removed_path p m
          | _ -> ())
        (List.rev removed)
  | _ ->
      own_type_replacements := saved;
      own_modtype_replacements := saved_modtypes
  end;
  sg'

(* A type defined as a removed path to a private row type (e.g. [type t =
   G(N).t] from strengthening, which drops row types) becomes a private row
   type with its own row type, rather than abstract. *)
and nondep_sig_item_with_row env va ids item =
  let default () = [ nondep_sig_item env va ids item ] in
  match item with
  | Sig_type (id, d, rs, vis) when !removing_own_applications && va = Co ->
      let row =
        match d.type_manifest with
        | Some ty ->
            begin match get_desc ty with
            | Tconstr ((Pdot (q, s) as p), _, _) when applies_own_module p ->
                begin match Env.find_type p env with
                | { type_private = Private; type_manifest = Some m; _ }
                  when Btype.has_constr_row m ->
                    let row_path = Path.Pdot (q, s ^ "#row") in
                    begin match Env.find_type row_path env with
                    | row_decl -> Some (row_path, row_decl)
                    | exception Not_found -> None
                    end
                | _ | exception Not_found -> None
                end
            | _ -> None
            end
        | None -> None
      in
      begin match row with
      | None -> default ()
      | Some (row_path, row_decl) ->
          let before = !own_type_replacements in
          match nondep_sig_item env va ids item with
          | Sig_type (_, { type_manifest = Some _; _ }, _, _) as item ->
              [ item ]
          | _ ->
              let row_id = Ident.create_local (Ident.name id ^ "#row") in
              (* Without the replacement of the path by this type itself. *)
              let saved = !own_type_replacements in
              own_type_replacements :=
                (row_path, Path.Pident row_id) :: before;
              Misc.try_finally
                ~always:(fun () -> own_type_replacements := saved)
                (fun () ->
                   match Ctype.nondep_type_decl env ids true d with
                   | { type_manifest = Some _; _ } as d' ->
                       let row_decl =
                         Ctype.nondep_type_decl env ids true
                           { row_decl with type_manifest = None }
                       in
                       [ Sig_type (row_id, row_decl, Trec_not, vis);
                         Sig_type (id, d', rs, vis) ]
                   | _ -> default ()
                   | exception Ctype.Nondep_cannot_erase _ -> default ())
      end
  | _ -> default ()

(* Where cleaning an item fails on a path [P] (e.g. a value of type
   [G(N).t], a record field of that type, or a package type
   [(module G(N).S)]), a copy of the definition of [P] is added to the
   signature before it, and replaces [P]: the result gets a type (or module
   type) of its own, as if the functor body had defined [type t = G(N).t].
   It is the same type, and types and module types have no runtime
   components, so this keeps the result sound. *)
and nondep_sig_item_synth env va ids item =
  if not (!removing_own_applications && va = Co) then
    nondep_sig_item_with_row env va ids item
  else nondep_sig_item_synth_aux env va ids item

(* Each path [P] removed in the signature being cleaned or its submodules
   gets an item [type P = R] (or [module type P = R]) in it, defining it as
   its replacement [R], unless it has an item of its own there already. So
   the result has the same items whether [P] was replaced (by a type of the
   result, or through a copy) or given a type of its own, e.g. in an
   interface without the module that replaces it in the implementation. *)
and removed_path_items env va ids =
  if not (!removing_own_applications && !binding_own_modules && va = Co)
  then []
  else begin
    let removed = List.rev !subtree_paths in
    let saved_subtree = !subtree_paths in
    Misc.try_finally ~always:(fun () -> subtree_paths := saved_subtree)
      (fun () ->
         List.filter_map (fun (p, is_modtype) ->
             if List.exists (Path.same p) !paths_with_items then None
             else
               let item =
                 if is_modtype then
                   Option.bind (replace_own_modtype p)
                     (modtype_alias_item env p)
                 else
                   Option.bind (replace_own_application p)
                     (alias_item env ids p)
               in
               if Option.is_some item then
                 paths_with_items := p :: !paths_with_items;
               item)
           removed)
  end

(* [type P = R], with the definition of [R]. *)
and alias_item env ids (p : Path.t) (r : Path.t) =
  match Env.find_type r env with
  | exception Not_found -> None
  | decl ->
      let manifest =
        Btype.newgenty (Tconstr (r, decl.type_params, ref Mnil))
      in
      match
        Ctype.nondep_type_decl env ids true
          { decl with type_manifest = Some manifest }
      with
      | decl ->
          Option.map (fun name ->
              Sig_type (Ident.create_local name, decl, Trec_not, Exported))
            (fresh_item_name (item_name env p))
      | exception Ctype.Nondep_cannot_erase _ -> None

(* [module type P = R]. *)
and modtype_alias_item env (p : Path.t) (r : Path.t) =
  match Env.find_modtype r env with
  | exception Not_found -> None
  | mtd ->
      Option.map (fun name ->
          Sig_modtype (Ident.create_local name,
                       { mtd with mtd_type = Some (Mty_ident r) }, Exported))
        (fresh_item_name (item_name env p))

and nondep_sig_item_synth_aux env va ids item =
    let rec attempt synthesized fuel =
      Ctype.nondep_last_bad_path := None;
      match nondep_sig_item_with_row env va ids item with
      | items ->
          (* A record or variant whose fields or constructors can't be
             cleaned became abstract: give the result types of its own for
             the paths in them, and keep its representation. *)
          begin match item, items with
          | Sig_type (id, d, _, _), [ Sig_type (_, d', _, _) ]
            when not (Btype.type_kind_is_abstract d)
                 && Btype.type_kind_is_abstract d'
                 && fuel > 0 && !synth_budget > 0 ->
              begin match kind_failure env ids d with
              | Some p ->
                  begin match synthesize env ids p with
                  | Some new_item ->
                      decr synth_budget;
                      let saved = !excluded_replacement_targets in
                      excluded_replacement_targets := id :: saved;
                      Misc.try_finally
                        ~always:(fun () ->
                          excluded_replacement_targets := saved)
                        (fun () -> attempt (new_item :: synthesized) (fuel - 1))
                  | None -> List.rev_append synthesized items
                  end
              | None -> List.rev_append synthesized items
              end
          | _ -> List.rev_append synthesized items
          end
      | exception (Ctype.Nondep_cannot_erase _ as exn)
        when fuel > 0 && !synth_budget > 0 ->
          decr synth_budget;
          begin match !Ctype.nondep_last_bad_path with
          | None -> raise exn
          | Some p ->
              match synthesize env ids p with
              | None -> raise exn
              | Some new_item ->
                  own_failed_item := None;
                  attempt (new_item :: synthesized) (fuel - 1)
          end
    in
    attempt [] 20

(* The first path that can't be removed from the fields or constructors of
   [decl]. *)
and kind_failure env ids decl =
  let exception Failed of Path.t option in
  let check ty =
    Ctype.nondep_last_bad_path := None;
    match Ctype.nondep_type env ids ty with
    | _ -> ()
    | exception Ctype.Nondep_cannot_erase _ ->
        raise (Failed !Ctype.nondep_last_bad_path)
  in
  match Btype.iter_type_expr_kind check decl.type_kind with
  | () -> None
  | exception Failed p -> p

(* A type or module type item of the signature being cleaned defined as
   [p], replacing it from now on. *)
and synthesize env ids (p : Path.t) =
  match p with
  | Pextra_ty (q, _) ->
      (* [t#] comes with [t] *)
      synthesize env ids q
  | _ ->
  if Option.is_some (replace_own_application p)
  || Option.is_some (replace_own_modtype p)
  then None
  else
    let rec unique name =
      match fresh_item_name name with
      | Some name -> name
      | None -> unique (name ^ "'")
    in
    let name = unique (item_name env p) in
    match Env.find_type p env with
    | decl ->
        let id = Ident.create_local name in
        let saved = !own_type_replacements in
        own_type_replacements := (p, Path.Pident id) :: saved;
        begin match
          Ctype.nondep_type_decl env ids true
            { decl with type_manifest = None }
        with
        | decl ->
            paths_with_items := p :: !paths_with_items;
            note_removed_path p false;
            Some (Sig_type (id, decl, Trec_not, Exported))
        | exception Ctype.Nondep_cannot_erase _ ->
            own_type_replacements := saved;
            None
        end
    | exception Not_found ->
        match Env.find_modtype p env with
        | { mtd_type = Some mty; _ } as mtd ->
            let mty =
              try
                Some (without_binding_own_modules (fun () ->
                  nondep_mty env Strict ids mty))
              with Ctype.Nondep_cannot_erase _ -> None
            in
            let id = Ident.create_local name in
            own_modtype_replacements :=
              (p, Path.Pident id) :: !own_modtype_replacements;
            paths_with_items := p :: !paths_with_items;
            note_removed_path p true;
            Some (Sig_modtype (id, { mtd with mtd_type = mty }, Exported))
        | { mtd_type = None; _ } as mtd ->
            let id = Ident.create_local name in
            own_modtype_replacements :=
              (p, Path.Pident id) :: !own_modtype_replacements;
            paths_with_items := p :: !paths_with_items;
            note_removed_path p true;
            Some (Sig_modtype (id, mtd, Exported))
        | exception Not_found -> None

and nondep_modtype_decl env ids mtd =
  {mtd with mtd_type =
              Option.map
                (fun mty ->
                   without_binding_own_modules (fun () ->
                     nondep_mty env Strict ids mty))
                mtd.mtd_type}

let nondep_supertype env ids = nondep_mty env Co ids

(* The result [mty] of an impure functor, without the paths that apply
   functors to its own modules: types whose definitions can't be expanded to
   avoid them become abstract. Raises [Ctype.Nondep_cannot_erase] if they
   can't be removed (e.g. from functor parameters or module type
   definitions). *)
exception Cannot_remove_own_application of Path.t option * string option

let remove_own_applications ?(copies = []) env mty =
  let saved_modtypes = !own_modtype_idents in
  own_modtype_idents := [];
  synth_budget := 500;
  own_item_stack := [];
  own_failed_item := None;
  Ctype.nondep_last_bad_path := None;
  let saved_copies = !own_module_copies in
  let saved_names = Hashtbl.copy own_module_names in
  let saved_current = !current_names in
  own_module_copies := copies;
  Hashtbl.reset own_module_names;
  current_names := Some [];
  let saved_removing = !removing_own_applications in
  let saved_binding = !binding_own_modules in
  let saved_own = !own_module_idents in
  removing_own_applications := true;
  binding_own_modules := true;
  reset_own_module_idents [];
  let saved_replacements = !own_type_replacements in
  let saved_modtype_replacements = !own_modtype_replacements in
  own_type_replacements := [];
  own_modtype_replacements := [];
  own_module_being_cleaned := None;
  Misc.try_finally
    ~always:(fun () ->
      removing_own_applications := saved_removing;
      binding_own_modules := saved_binding;
      reset_own_module_idents saved_own;
      own_type_replacements := saved_replacements;
      own_modtype_replacements := saved_modtype_replacements;
      own_module_being_cleaned := None;
      own_module_copies := saved_copies;
      Hashtbl.reset own_module_names;
      Hashtbl.iter (Hashtbl.replace own_module_names) saved_names;
      current_names := saved_current;
      own_modtype_idents := saved_modtypes;
      own_item_stack := [])
    (fun () ->
       try nondep_supertype env [] mty
       with Ctype.Nondep_cannot_erase _ ->
         let item =
           match !own_failed_item with
           | Some [ item ] -> Some item
           | Some items -> Some (String.concat "." items)
           | None -> None
         in
         raise
           (Cannot_remove_own_application (!Ctype.nondep_last_bad_path, item)))
let nondep_sig env ids = nondep_sig env Co ids
let nondep_sig_item env ids = nondep_sig_item env Co ids

let enrich_typedecl env p id decl =
  match decl.type_manifest with
    Some _ -> decl
  | None ->
    match Env.find_type p env with
    | exception Not_found -> decl
        (* Type which was not present in the signature, so we don't have
           anything to do. *)
    | orig_decl ->
        if decl.type_arity <> orig_decl.type_arity then
          decl
        else begin
          let orig_ty =
            Ctype.reify_univars env
              (Btype.newgenty(Tconstr(p, orig_decl.type_params, ref Mnil)))
          in
          let new_ty =
            Ctype.reify_univars env
              (Btype.newgenty(Tconstr(Pident id, decl.type_params, ref Mnil)))
          in
          let env = Env.add_type ~check:false id decl env in
          match Ctype.mcomp env orig_ty new_ty with
          | exception Ctype.Incompatible -> decl
              (* The current declaration is not compatible with the one we got
                 from the signature. We should just fail now, but then, we could
                 also have failed if the arities of the two decls were
                 different, which we didn't. *)
          | () ->
              let orig_ty =
                Btype.newgenty(Tconstr(p, decl.type_params, ref Mnil))
              in
              let type_unboxed_version =
                Option.map
                  (fun d ->
                    let orig_ty_unboxed =
                      Btype.newgenty
                        (Tconstr
                           (Path.unboxed_version p, decl.type_params, ref Mnil))
                    in
                    { d with
                      type_manifest = Some orig_ty_unboxed;
                      type_ikind =
                        Types.ikinds_todo
                          (Format_doc.asprintf "enrich unboxed path=%a"
                             Path.print (Path.unboxed_version p))
                    })
                  decl.type_unboxed_version
              in
              { decl with
                type_manifest = Some orig_ty;
                type_unboxed_version;
                type_ikind =
                  Types.ikinds_todo
                    (Format_doc.asprintf "enrich manifest path=%a" Path.print p)
              }
        end

let rec enrich_modtype env p mty =
  match expand env mty with
    Mty_signature sg ->
      Mty_signature(List.map (enrich_item env p) sg)
  | _ ->
      mty

and enrich_item env p = function
    Sig_type(id, decl, rs, priv) ->
      Sig_type(id,
                enrich_typedecl env (Pdot(p, Ident.name id)) id decl, rs, priv)
  | Sig_module(id, pres, md, rs, priv, ment) ->
      Sig_module(id, pres,
                  {md with
                   md_type = enrich_modtype env
                       (Pdot(p, Ident.name id)) md.md_type},
                 rs,
                 priv, ment)
  | item -> item

let rec type_and_jkind_paths env p mty =
  match scrape env mty with
  | Mty_ident _ | Mty_alias _ | Mty_functor _ | Mty_strengthen _ ->
    ~types:[], ~jkinds:[]
  | Mty_signature sg -> type_and_jkind_paths_sig env p sg

and type_and_jkind_paths_sig env p sg =
  match sg with
  | [] -> ~types:[], ~jkinds:[]
  | Sig_type(id, _decl, _, _) :: rem ->
    let ~types, ~jkinds = type_and_jkind_paths_sig env p rem in
    ~types:(Pdot(p, Ident.name id) :: types), ~jkinds
  | Sig_jkind(id, _decl, _) :: rem ->
    let ~types, ~jkinds = type_and_jkind_paths_sig env p rem in
    ~types, ~jkinds:(Pdot(p, Ident.name id) :: jkinds)
  | Sig_module(id, pres, md, _, _, ment) :: rem ->
    let ~types:nested_types, ~jkinds:nested_jkinds =
      type_and_jkind_paths env (Pdot(p, Ident.name id)) md.md_type
    in
    let env =
      Env.add_module_declaration ~check:false ~ment id pres md
        env
    in
    let ~types:rem_types, ~jkinds:rem_jkinds =
      type_and_jkind_paths_sig env p rem
    in
    ~types:(nested_types @ rem_types), ~jkinds:(nested_jkinds @ rem_jkinds)
  | Sig_modtype(id, decl, _) :: rem ->
    type_and_jkind_paths_sig (Env.add_modtype id decl env) p rem
  | (Sig_value _ | Sig_typext _ | Sig_class _ | Sig_class_type _) :: rem ->
    type_and_jkind_paths_sig env p rem

let rec no_code_needed_mod env pres mty =
  match pres with
  | Mp_absent -> true
  | Mp_present -> begin
      match scrape env mty with
        Mty_ident _ -> false
      | Mty_signature sg -> no_code_needed_sig env sg
      | Mty_functor _ -> false
      | Mty_alias _ -> false
      | Mty_strengthen _ -> false
    end

and no_code_needed_sig env sg =
  match sg with
    [] -> true
  | Sig_value(_id, decl, _) :: rem ->
      begin match decl.val_kind with
      | Val_prim _ -> no_code_needed_sig env rem
      | _ -> false
      end
  | Sig_module(id, pres, md, _, _, ment) :: rem ->
      no_code_needed_mod env pres md.md_type &&
      no_code_needed_sig
        (Env.add_module_declaration ~check:false ~ment
           id pres md env)
        rem
  | (Sig_type _ | Sig_modtype _ | Sig_class_type _ | Sig_jkind _) :: rem ->
      no_code_needed_sig env rem
  | (Sig_typext _ | Sig_class _) :: _ ->
      false

let no_code_needed env mty = no_code_needed_mod env Mp_present mty

(* Check whether a module type may return types *)

module Contains_type_or_jkind = struct
  type t = Type | Jkind

  let to_string_plural = function
    | Type -> "types"
    | Jkind -> "kinds"

  exception Contains of t

  let rec contains_type_or_jkind env mty =
    match scrape env mty with
      Mty_ident _ -> raise (Contains Type) (* PR#6427 *)
    | Mty_signature sg ->
        contains_type_or_jkind_sig env sg
    | Mty_functor (_, body, _, _) ->
        contains_type_or_jkind env body
    | Mty_alias _ ->
        ()
    | Mty_strengthen _ -> raise (Contains Type)

  and contains_type_or_jkind_sig env =
    List.iter (contains_type_or_jkind_item env)

  and contains_type_or_jkind_item env = function
      Sig_type (_,({type_manifest = None} |
                   {type_kind = Type_abstract _; type_private = Private}),_, _)
    | Sig_modtype _
    | Sig_typext (_, {ext_args = Cstr_record _}, _, _) ->
        (* We consider that extension constructors with an inlined
           record create a type (the inlined record), even though
           it would be technically safe to ignore that considering
           the current constraints which guarantee that this type
           is kept local to expressions.  *)
        raise (Contains Type)
    | Sig_jkind (_, {jkind_manifest = None; _}, _) ->
        raise (Contains Jkind)
    | Sig_module (_, _, {md_type = mty}, _, _, _) ->
        contains_type_or_jkind env mty
    | Sig_value _
    | Sig_type _
    | Sig_typext _
    | Sig_class _
    | Sig_class_type _
    | Sig_jkind _ ->
        ()

  let check env mty =
    try contains_type_or_jkind env mty; None with Contains tj -> Some tj
end


(* Remove module aliases from a signature *)

let rec get_prefixes = function
  | Pident _ -> Path.Set.empty
  | Pdot (p, _) | Papply (p, _) | Pextra_ty (p, _)
    -> Path.Set.add p (get_prefixes p)

let rec get_arg_paths = function
  | Pident _ -> Path.Set.empty
  | Pdot (p, _) | Pextra_ty (p, _) -> get_arg_paths p
  | Papply (p1, p2) ->
      Path.Set.add p2
        (Path.Set.union (get_prefixes p2)
           (Path.Set.union (get_arg_paths p1) (get_arg_paths p2)))

let rec rollback_path subst p =
  try Pident (Path.Map.find p subst)
  with Not_found ->
    match p with
      Pident _ | Papply _ -> p
    | Pdot (p1, s) ->
        let p1' = rollback_path subst p1 in
        if Path.same p1 p1' then p else rollback_path subst (Pdot (p1', s))
    | Pextra_ty (p1, extra) ->
        let p1' = rollback_path subst p1 in
        if Path.same p1 p1' then p
        else rollback_path subst (Pextra_ty (p1', extra))

let rec collect_ids subst bindings p =
    begin match rollback_path subst p with
      Pident id ->
        let ids =
          try collect_ids subst bindings (Ident.find_same id bindings)
          with Not_found -> Ident.Set.empty
        in
        Ident.Set.add id ids
    | _ -> Ident.Set.empty
    end

let collect_arg_paths mty =
  let open Btype in
  let paths = ref Path.Set.empty
  and subst = ref Path.Map.empty
  and bindings = ref Ident.empty in
  (* let rt = Ident.create "Root" in
     and prefix = ref (Path.Pident rt) in *)
  with_type_mark begin fun mark ->
    let super = type_iterators mark in
    let it_path p = paths := Path.Set.union (get_arg_paths p) !paths
    and it_signature_item it si =
      super.it_signature_item it si;
      match si with
      | Sig_module (id, _, {md_type=Mty_alias p}, _, _, _) ->
          bindings := Ident.add id p !bindings
      | Sig_module (id, _, {md_type=Mty_signature sg}, _, _, _) ->
          List.iter
            (function Sig_module (id', _, _, _, _, _) ->
                subst :=
                  Path.Map.add (Pdot (Pident id, Ident.name id')) id' !subst
              | _ -> ())
            sg
      | _ -> ()
    in
    let it = {super with it_path; it_signature_item} in
    it.it_module_type it mty;
    Path.Set.fold (fun p -> Ident.Set.union (collect_ids !subst !bindings p))
      !paths Ident.Set.empty
  end

type remove_alias_from =
  | Alias of Ident.t
  | Strengthening
type remove_alias_args =
    { mutable modified: bool;
      exclude: remove_alias_from -> Path.t -> bool;
      scrape: Env.t -> module_type -> module_type }

let rec remove_aliases_mty env args pres mty =
  let args' = {args with modified = false} in
  let res =
    match args.scrape env mty with
      Mty_signature sg ->
        Mp_present, Mty_signature (remove_aliases_sig env args' sg)
    | Mty_alias _ ->
        let mty' = scrape_alias env mty in
        if mty' = mty then begin
          pres, mty
        end else begin
          args'.modified <- true;
          remove_aliases_mty env args' Mp_present mty'
        end
    | Mty_strengthen (mty,p,Aliasable) when not (args.exclude Strengthening p) ->
        let mty = strengthen ~aliasable:false mty p in
        args'.modified <- true;
        Mp_present, mty
    | mty ->
        Mp_present, mty
  in
  if args'.modified then begin
    args.modified <- true;
    res
  end else begin
    pres, mty
  end

and remove_aliases_sig env args sg =
  match sg with
    [] -> []
  | Sig_module(id, pres, md, rs, priv, ment) :: rem  ->
      let pres, mty =
        match md.md_type with
          Mty_alias p when args.exclude (Alias id) p ->
            pres, md.md_type
        | mty ->
            remove_aliases_mty env args pres mty
      in
      let env =
        Env.add_module_declaration ~check:false ~ment id pres
          {md with md_type = mty} env
      in
      Sig_module(id, pres, {md with md_type = mty} , rs, priv, ment) ::
      remove_aliases_sig env args rem
  | Sig_modtype(id, mtd, priv) :: rem ->
      Sig_modtype(id, mtd, priv) ::
      remove_aliases_sig (Env.add_modtype id mtd env) args rem
  | it :: rem ->
      it :: remove_aliases_sig env args rem

let scrape_for_functor_arg env mty =
  let exclude _id p =
    try ignore (Env.find_module p env); true with Not_found -> false
  in
  let _, mty =
    remove_aliases_mty env {modified=false; exclude; scrape} Mp_present mty
  in
  mty

let scrape_for_type_of ~remove_aliases env mty =
  if remove_aliases then begin
    let excl = collect_arg_paths mty in
    let exclude id _p = match id with
      | Alias id -> Ident.Set.mem id excl
      | Strengthening -> false
    in
    let scrape _ mty = mty in
    let _, mty =
      remove_aliases_mty env {modified=false; exclude; scrape} Mp_present mty
    in
    mty
  end else begin
    let _, mty = scrape_for_type_of env Mp_present mty in
    mty
  end

(* Lower non-generalizable type variables *)

type escape = { var : type_expr; kind : Path.t }
exception Escape of escape

let lower_nongen nglev mty =
  let open Btype in
  with_type_mark begin fun mark ->
    let super = type_iterators mark in
    let it_do_type_expr it ty =
      match get_desc ty with
        Tvar { jkind } ->
          let level = get_level ty in
          if level < generic_level && level > nglev then (
            set_level ty nglev;
            match Jkind.update_level Env.empty nglev jkind with
            | Ok None -> ()
            | Ok (Some jkind) -> set_var_jkind ty jkind
            | Error Rigid ->
              Misc.fatal_error "Ctype.lower_nongen: rigid sort variable"
            | Error (Escape kind) ->
              raise (Escape { var = ty; kind }))
      | _ ->
          super.it_do_type_expr it ty
    in
  let it_mode_expr m =
    if not (Mode.With_locality.check_generic m) then
      Mode.With_locality.update_level nglev m
  in
  let it = {super with it_do_type_expr; it_mode_expr} in
  try it.it_module_type it mty; Ok ()
  with Escape { var; kind } -> Error { var; kind }
  end
