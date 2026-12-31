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

(* Substitutions *)

open Misc
open Path
open Types
open Btype

open Local_store

module Jkind = Btype.Jkind0

type jkind_error =
  | Unconstrained_jkind_variable

exception Error of Location.t * jkind_error

type type_replacement =
  | Path of Path.t
  | Type_function of { params : type_expr list; body : type_expr }

type kind_replacement =
  | Jkind_path of Path.t
  | Jkind_const of jkind_const_desc_lr

type additional_action =
  | Prepare_for_saving of
      { prepare_jkind : 'l 'r. Location.t -> ('l * 'r) jkind -> ('l * 'r) jkind;
        prepare_mode :
          For_copy.copy_scope -> Mode.With_locality.lr -> Mode.With_locality.lr;
        prepare_modality : Mode.Modality.t -> Mode.Modality.t;
        prepare_ident : Ident.t -> Ident.t
      }
    (* The [prepare_jkind] function should be applied to all jkinds when
       saving; this commons them up, truncates their histories, and runs
       a check that all unconstrained variables have been defaulted to value.

       The [prepare_mode]/[prepare_modality] functions should be applied to all
       modes/modalities when saving; this ensures the saved file doesn't contain
       mode variables.

       The [prepare_ident] function is applied to bound identifiers when saving,
       giving them deterministic stamps so the saved [.cmi] is reproducible. *)
  | Duplicate_variables
  | No_action

(* These represent maps from variable ids to the corresponding sort vars.
   The reason for their existence is ensuring that the same variable id maps
   to the same physical variable being saved to a cmi or loaded from a cmi. *)
type sort_map =
  | Saving of (Jkind_types.Sort.Var.id, Jkind_types.Sort.var) Hashtbl.t
    (* saving to a cmi *)
  | Loading of (Jkind_types.Sort.Var.id, Jkind_types.Sort.var) Hashtbl.t
    (* loading from a cmi *)
  | Nothing
    (* substitution has nothing to do with cmi operations *)

(* [module_path modules path] applies the module substitution [modules] to
   [path] (i.e., replaces it or its subcomponents where applicable). *)
let rec module_path modules path =
  match Path.Map.find_opt path modules with
  | Some p -> p
  | None ->
    match path with
    | Pident _ -> path
    | Pdot(p, n) ->
       Pdot(module_path modules p, n)
    | Papply(p1, p2) ->
       Papply(module_path modules p1, module_path modules p2)
    | Pextra_ty _ ->
       fatal_error "Subst.module_path"

module Values : sig
  type t

  val empty : t

  val add : (Ident.t * Path.t) list -> t -> t

  (** [add_lazy bindings vals] is similar to [add (Lazy.force bindings) vals],
      but may delay forcing the lazy to lookup time. No assumption should be
      made over when the lazy is forced. *)
  val add_lazy : (Ident.t * Path.t) list Lazy.t -> t -> t

  (** [compose first modules second] returns [second o modules o first], the
      value substitution where an identifier bound in [first] maps to its path
      in [first], rewritten by [modules] (if it is a module component) or
      [second] (if it is an identifier). Identifiers not bound in [first] are
      looked up in [second]. *)
  val compose : t -> Path.t Path.Map.t -> t -> t

  val path : modules:Path.t Path.Map.t -> t -> Path.t -> Path.t
  [@@warning "-32"]
end = struct
  type t =
    | Empty
    | Bindings of { bindings : (Ident.t * Path.t) list; rest : t }
    | Lazy_bindings of
        { bindings : (Ident.t * Path.t) list Lazy.t; rest : t }
    | Composed of { first : t; modules : Path.t Path.Map.t; second : t }
  (* For value substitutions, lookups are more rare than insertions. They are
     only used for type-level expressions (rare). As such, the internal
     representation favors insertions over lookups: insertions are constant time
     with [Bindings] and [Lazy_bindings], as is composition with [Composed],
     and, in exchange, lookups are linear time. If the balance ever changes, it
     could make sense to use maps and make both logarithmic. The interface
     intentionally does not constrain the exact implementation. *)

  let empty = Empty

  let add bindings rest = Bindings { bindings; rest }

  let add_lazy bindings rest = Lazy_bindings { bindings; rest }

  let compose first modules second =
    match first with
    | Empty -> second
    | Bindings _ | Lazy_bindings _ | Composed _ ->
      Composed { first; modules; second }

  let rec path ~modules vals p =
    match p with
    | Pident id -> Option.value (find id vals) ~default:p
    | Pdot (q, n) -> Pdot (module_path modules q, n)
    | Papply _ | Pextra_ty _ -> fatal_error "Subst.Values.path"

  and find id = function
    | Empty -> None
    | Bindings { bindings; rest } -> find_binding id bindings rest
    | Lazy_bindings { bindings; rest } ->
      find_binding id (Lazy.force bindings) rest
    | Composed { first; modules; second } ->
      match find id first with
      | Some p -> Some (path ~modules second p)
      | None -> find id second

  and find_binding id bindings rest =
    match List.find (fun (id', _) -> Ident.same id id') bindings with
    | _, p -> Some p
    | exception Not_found -> find id rest
end

type s =
  { types: type_replacement Path.Map.t;
    modules: Path.t Path.Map.t;
    modtypes: module_type Path.Map.t;
    jkinds: kind_replacement Path.Map.t;
    values: Values.t;

    additional_action: additional_action;
    sort_var_mapping: sort_map;

    loc: Location.t option;
    item_names: (string * string) list;
    mutable last_compose: (s * s) option  (* Memoized composition *)
  }

type 'a subst = s
type safe = [`Safe]
type unsafe = [`Unsafe]
type t = safe subst
exception Module_type_path_substituted_away of Path.t * Types.module_type

module Ikind_substitution = struct
  type type_lookup_result =
    | Lookup_identity
    | Lookup_path of Path.t
    | Lookup_type_fun of type_expr list * type_expr

  type jkind_lookup_result =
    | Lookup_jkind_identity
    | Lookup_jkind_path of Path.t
    | Lookup_jkind_const of jkind_const_desc_lr

  let substitute_decl_ikind_with_lookup :
      (lookup_type:(Path.t -> type_lookup_result) ->
       lookup_jkind:(Path.t -> jkind_lookup_result) ->
       type_ikind -> type_ikind) ref =
    ref (fun ~lookup_type:_ ~lookup_jkind:_ ikind_entry -> ikind_entry)
end

let identity =
  { types = Path.Map.empty;
    modules = Path.Map.empty;
    modtypes = Path.Map.empty;
    jkinds = Path.Map.empty;
    values = Values.empty;
    additional_action = No_action;
    sort_var_mapping = Nothing;
    loc = None;
    item_names = [];
    last_compose = None;
  }

let for_loading_cmi () =
  { identity with sort_var_mapping = Loading (Hashtbl.create 17) }

(* Add a replacement for both a path and its unboxed version, even if that
   unboxed version doesn't exist (as we can't tell here whether it exists).
   Asserts we never add an unboxed version directly. *)
let add_type_replacement types id replacement =
  match replacement with
  | Path p ->
    let types = Path.Map.add id (Path p) types in
    if Path.is_unboxed_version p then
      types
    else
      Path.Map.add
        (Path.unboxed_version id) (Path (Path.unboxed_version p)) types
  | Type_function { params; body } ->
    let types = Path.Map.add id (Type_function { params; body }) types in
    match get_desc body with
    | Tconstr (path, args, _)
      when not (Path.is_unboxed_version path) ->
      let body =
        newty3 ~level:(get_level body) ~scope:(get_scope body)
          (Tconstr(Path.unboxed_version path, args, ref Mnil))
      in
      Path.Map.add
        (Path.unboxed_version id) (Type_function { params; body }) types
    | _ -> types

let unsafe x = x

let add_type id p s =
  let types = add_type_replacement s.types (Pident id) (Path p) in
  { s with types; last_compose = None }

let add_module id p s =
  { s with modules = Path.Map.add (Pident id) p s.modules; last_compose = None }

(* Items generated when cleaning the result of a functor that isn't pure are
   named after the paths they stand for (see [Mtype]), which may mention the
   functor's parameters: substituting a path for a parameter also replaces
   the parameter's name in these names (the only ones containing [.] or
   [(]), so that they agree with those generated for the applied path. *)
let add_item_name param name s =
  { s with item_names = s.item_names @ [param, name]; last_compose = None }

module Item_name = struct
  type t = Atom of string | Dot of t * string | App of t * t

  exception Unparsable

  let parse str =
    let len = String.length str in
    (* The end of the component starting at [i] *)
    let rec component i depth =
      if i >= len then i
      else match str.[i] with
        | '[' -> component (i + 1) (depth + 1)
        | ']' -> component (i + 1) (depth - 1)
        | '.' | '(' | ')' when depth = 0 -> i
        | _ -> component (i + 1) depth
    in
    let rec name i =
      let j = component i 0 in
      if j = i then raise Unparsable;
      rest (Atom (String.sub str i (j - i))) j
    and rest t i =
      if i >= len || str.[i] = ')' then t, i
      else match str.[i] with
        | '.' ->
            let j = component (i + 1) 0 in
            if j = i + 1 then raise Unparsable;
            rest (Dot (t, String.sub str (i + 1) (j - i - 1))) j
        | '(' ->
            let arg, j = name (i + 1) in
            if j >= len || str.[j] <> ')' then raise Unparsable;
            rest (App (t, arg)) (j + 1)
        | _ -> raise Unparsable
    in
    match name 0 with
    | t, i when i = len -> Some t
    | _ | exception Unparsable -> None

  let rec print b = function
    | Atom s -> Buffer.add_string b s
    | Dot (t, s) -> print b t; Buffer.add_char b '.'; Buffer.add_string b s
    | App (t, u) ->
        print b t; Buffer.add_char b '('; print b u; Buffer.add_char b ')'

  let rec subst param name = function
    | Atom s when String.equal s param -> Atom name
    | Atom _ as t -> t
    | Dot (t, s) -> Dot (subst param name t, s)
    | App (t, u) -> App (subst param name t, subst param name u)

  (* Replace the subterms [old] by [new_] *)
  let rec subst_term old new_ t =
    if t = old then new_
    else match t with
      | Atom _ -> t
      | Dot (t, s) -> Dot (subst_term old new_ t, s)
      | App (t, u) -> App (subst_term old new_ t, subst_term old new_ u)

  let to_string t =
    let b = Buffer.create 64 in
    print b t;
    Buffer.contents b

  let is_generated n = String.exists (fun c -> c = '.' || c = '(') n
end

(* The name [n] of an item of [new_prefix], a path to the same module as
   [old_prefix] but with different functor arguments, given its name in
   [old_prefix] (generated names mention the arguments of the applications
   they come from, see [add_item_name]). *)
let item_name_in_prefix ~old_prefix ~new_prefix n =
  if old_prefix == new_prefix || not (Item_name.is_generated n) then n
  else
    let rec args (p : Path.t) (p' : Path.t) acc =
      match p, p' with
      | Papply (f, a), Papply (f', a') ->
          let acc =
            let a = Path.name a and a' = Path.name a' in
            if String.equal a a' then acc else (a, a') :: acc
          in
          args f f' acc
      | Pdot (p, _), Pdot (p', _) | Pextra_ty (p, _), Pextra_ty (p', _) ->
          args p p' acc
      | _ -> acc
    in
    match args old_prefix new_prefix [] with
    | [] -> n
    | changes ->
        match Item_name.parse n with
        | None -> n
        | Some t ->
            let t' =
              List.fold_left (fun t (a, a') ->
                  match Item_name.parse a with
                  | None -> t
                  | Some old ->
                      Item_name.subst_term old (Item_name.Atom a') t)
                t changes
            in
            if t' = t then n else Item_name.to_string t'

let item_name s n =
  match s.item_names with
  | [] -> n
  | names when Item_name.is_generated n ->
      begin match Item_name.parse n with
      | None -> n
      | Some t ->
          let t' =
            List.fold_left (fun t (param, name) -> Item_name.subst param name t)
              t names
          in
          let b = Buffer.create (String.length n) in
          Item_name.print b t';
          let n' = Buffer.contents b in
          if String.equal n n' then n else n'
      end
  | _ -> n

let add_modtype_gen p ty s =
  { s with modtypes = Path.Map.add p ty s.modtypes; last_compose = None }
let add_modtype_path p p' s = add_modtype_gen p (Mty_ident p') s
let add_modtype id p s = add_modtype_path (Pident id) p s

let add_jkind_path id p s =
  { s with jkinds = Path.Map.add id (Jkind_path p) s.jkinds;
           last_compose = None }
let add_jkind id p s = add_jkind_path (Pident id) p s

let add_value id p s =
  { s with values = Values.add [id, p] s.values; last_compose = None }

let add_values vals s =
  { s with values = Values.add vals s.values; last_compose = None }

let add_lazy_values vals s =
  { s with values = Values.add_lazy vals s.values; last_compose = None }

type additional_action_config =
  | Duplicate_variables
  | Prepare_for_saving

(* Memoize the built-in jkinds, either best or not-best *)
module Builtins_memo : sig
  val find :
    quality:('l * 'r) jkind_quality ->
    ran_out_of_fuel_during_normalize:bool ->
    ('l * 'r) Jkind.Const.t ->
    ('l * 'r) jkind option
end = struct
  open Allowance

  type 'd builtins = ('d Jkind.Const.t * 'd jkind) list

  let make_builtins
        (type l r)
        (quality : (l * r) jkind_quality)
        ~ran_out_of_fuel_during_normalize
    : (l * r) builtins
    =
    let const_builtins =
      (* These are the versions with concrete kinds in the descs. *)
      List.map
        (fun (builtin : Jkind.Const.Builtin.t) ->
           Longident.Lident builtin.name, builtin.jkind)
        Jkind.Const.Builtin.common_jkinds
    in
    let const_predefs =
      (* These are the versions with paths in the descs *)
      List.map
        (fun p -> Longident.Lident (Ident.name p),
                  Jkind.Const.of_path (Pident p))
        Predef.all_predef_jkinds
    in
    List.map (fun (name, const_jkind) ->
      let const_jkind =
        const_jkind |> Jkind.Const.allow_left |> Jkind.Const.allow_right
      in
      const_jkind,
      Jkind.of_const
        const_jkind
        ~quality
        ~ran_out_of_fuel_during_normalize
        ~annotation:
          (Some { pjka_loc = Location.none;
                  pjka_desc = Pjk_abbreviation { loc = Location.none;
                                                 txt = name } })
        ~why:Jkind_intf.History.Imported)
      (const_builtins @ const_predefs)

  let best_builtins =
    let sufficient_fuel =
      make_builtins Best ~ran_out_of_fuel_during_normalize:false
    in
    let ran_out_of_fuel =
      make_builtins Best ~ran_out_of_fuel_during_normalize:true
    in
    fun ~ran_out_of_fuel_during_normalize : (allowed * disallowed) builtins ->
      match ran_out_of_fuel_during_normalize with
      | false -> sufficient_fuel
      | true -> ran_out_of_fuel

  let not_best_builtins =
    let sufficient_fuel =
      make_builtins Not_best ~ran_out_of_fuel_during_normalize:false
    in
    let ran_out_of_fuel =
      make_builtins Not_best ~ran_out_of_fuel_during_normalize:true
    in
    fun ~ran_out_of_fuel_during_normalize : (allowed * allowed) builtins ->
      match ran_out_of_fuel_during_normalize with
      | false -> sufficient_fuel
      | true -> ran_out_of_fuel

  let find
        (type l r)
        ~(quality : (l * r) jkind_quality)
        ~ran_out_of_fuel_during_normalize
        (const : (l * r) Jkind.Const.t)
    : (l * r) jkind option
    =
    (match quality with
     | Best ->
       List.find_opt (fun ((builtin, _) : (allowed * disallowed) Jkind.Const.t * _) ->
         Jkind.Const.shallow_no_with_bounds_and_equal
           (const |> Jkind.Const.disallow_right)
           (builtin |> Jkind.Const.allow_left))
       (best_builtins ~ran_out_of_fuel_during_normalize)
       |> Option.map (fun (_, jkind) -> jkind |> Jkind.allow_left)
     | Not_best ->
       List.find_opt (fun (builtin, _) ->
         Jkind.Const.shallow_no_with_bounds_and_equal
           const
           (builtin |> Jkind.Const.allow_left |> Jkind.Const.allow_right))
         (not_best_builtins ~ran_out_of_fuel_during_normalize)
       |> Option.map (fun (_, jkind) -> jkind |> Jkind.allow_left |> Jkind.allow_right)
    )
end

let with_additional_action =
  fun (config : additional_action_config) s ->
  (* CR layouts: it would be better to put all this stuff outside this
     function, but it's in here because we really want to tailor the reason
     to describe the module a symbol is imported from. But RAE's initial
     attempt to do this based on filename caused spurious "inconsistent
     assumption" errors that couldn't immediately be solved. Revisit
     with a better approach.
  *)
  let (additional_action, sort_var_mapping) : additional_action * sort_map =
    match config with
    | Duplicate_variables -> Duplicate_variables, Nothing
    | Prepare_for_saving ->
        let prepare_jkind (type l r) loc (jkind : (l * r) jkind) =
          match Jkind.get_const jkind with
          | Some const ->
            let memoized =
              Builtins_memo.find
                ~quality:jkind.quality
                ~ran_out_of_fuel_during_normalize:
                  jkind.ran_out_of_fuel_during_normalize
                const
            in
            begin match memoized with
            | Some jkind -> jkind
            | None ->
              Jkind.of_const
                ~quality:jkind.quality
                ~ran_out_of_fuel_during_normalize:
                  jkind.ran_out_of_fuel_during_normalize
                const
                ~annotation:None
                ~why:Imported
            end
          | None -> raise(Error (loc, Unconstrained_jkind_variable))
        in
        (* modes and modalities should have been zapped already *)
        (* if a mode is generic we copy it persistently for saving *)
        let prepare_mode copy_scope mode =
          if Mode.With_locality.check_generic mode
          then For_copy.mode_copy_for_saving copy_scope mode
          else if !Clflags.keep_locs
          then Mode.With_locality.to_of_const_exn mode
          else Mode.With_locality.(mode |> to_const_exn |> of_const)
        in
        let prepare_modality modality =
          Mode.Modality.(modality |> to_const_exn|> of_const)
        in
        let bound_ident_stamp = ref 0 in
        let prepare_ident id =
          incr bound_ident_stamp;
          Ident.rename_with_stamp !bound_ident_stamp id
        in
        Prepare_for_saving
          { prepare_jkind; prepare_mode; prepare_modality; prepare_ident },
        Saving (Hashtbl.create 17)
  in
  { s with
    additional_action;
    sort_var_mapping;
    last_compose = None;
  }

let change_locs s loc = { s with loc = Some loc; last_compose = None }

let loc s x =
  match s.loc with
  | Some l -> l
  | None -> begin
      match s.additional_action with
      | Prepare_for_saving _ | Duplicate_variables ->
          if not !Clflags.keep_locs then Location.none else x
      | No_action -> x
    end

let remove_loc =
  let open Ast_mapper in
  {default_mapper with location = (fun _this _loc -> Location.none)}

let is_not_doc = function
  | {Parsetree.attr_name = {Location.txt = "ocaml.doc"}; _} -> false
  | {Parsetree.attr_name = {Location.txt = "ocaml.text"}; _} -> false
  | {Parsetree.attr_name = {Location.txt = "doc"}; _} -> false
  | {Parsetree.attr_name = {Location.txt = "text"}; _} -> false
  | _ -> true

let attrs s x =
  (* Now that we track [Duplicate_variables] and [Prepare_for_saving] as
     separate states, we should reconsider whether the [Duplicate_variables]
     callsites really need to scrub docs and locations. For now, we're keeping
     the scrubbing behavior for backward compatibility.
  *)
  let x =
    match s.additional_action with
    | Prepare_for_saving _ | Duplicate_variables ->
        if not !Clflags.keep_docs
        then List.filter is_not_doc x
        else x
    | No_action -> x
  in
  match s.additional_action with
  | Prepare_for_saving _ | Duplicate_variables ->
      if not !Clflags.keep_locs
      then remove_loc.Ast_mapper.attributes remove_loc x
      else x
  | No_action -> x

let module_path s path = module_path s.modules path

let modtype_path s path =
      match Path.Map.find path s.modtypes with
      | Mty_ident p -> p
      | Mty_alias _ | Mty_signature _ | Mty_functor _
      | Mty_strengthen _ as mty ->
         raise (Module_type_path_substituted_away (path,mty))
      | exception Not_found ->
         match path with
         | Pdot(p, n) ->
            let p' = module_path s p in
            Pdot(p', item_name s
                       (item_name_in_prefix ~old_prefix:p ~new_prefix:p' n))
         | Papply _ | Pextra_ty _ ->
            fatal_error "Subst.modtype_path"
         | Pident _ -> path

exception Not_path
let jkind_path s path =
  match Path.Map.find path s.jkinds with
  | Jkind_path p -> p
  | Jkind_const _ -> fatal_error "Subst.jkind_path: kind_const"
  | exception Not_found ->
    match path with
    | Pident _ -> path
    | Pdot(p, n) ->
       Pdot(module_path s p, n)
    | Papply(_, _) | Pextra_ty _ ->
       fatal_error "Subst.jkind_path"

let extension_constructor_path s path =
  match path with
  | Pident _ -> path
  | Pdot(p, n) -> Pdot(module_path s p, n)
  | Papply _ | Pextra_ty _ -> fatal_error "Subst.extension_constructor_path"

let rec type_path s path =
  match Path.Map.find path s.types with
  | Path p -> p
  | Type_function _ -> raise Not_path
  | exception Not_found ->
     match path with
     | Pident _ -> path
     | Pdot(p, n) ->
        let p' = module_path s p in
        Pdot(p', item_name s
                   (item_name_in_prefix ~old_prefix:p ~new_prefix:p' n))
     | Papply _ ->
        fatal_error "Subst.type_path"
     | Pextra_ty (p, extra) ->
         match extra with
         | Pcstr_ty _ | Punboxed_ty ->
           Pextra_ty (type_path s p, extra)
         | Pext_ty -> Pextra_ty (extension_constructor_path s p, extra)

let to_subst_by_type_function s p =
  match Path.Map.find p s.types with
  | Path _ -> false
  | Type_function _ -> true
  | exception Not_found -> false

(* Special type ids for saved signatures *)

let new_type_id = s_ref (-1)
let reset_additional_action_id () =
  new_type_id := -1;
  Mode.reset_persistent_id ();
  Jkind_types.Sort.reset_cmi_sort_id ()

let newpersty desc =
  decr new_type_id;
  create_expr
    desc ~level:generic_level ~scope:Btype.lowest_level ~id:!new_type_id

(* CR layouts: remove this. While we're still developing, though, it might
   be nice to get the location of this kind of error. *)
(* We use a ref instead of passing [loc] as an argument to [typexp]
   because the ref requires no modifications to the body of [typexp],
   reducing the chance of merge conflicts. This location is not critical --
   it just makes an error message more useful in case of a compiler bug.
   We may decide to get rid of this check someday, too.
*)
let location_for_jkind_check_errors = ref Location.none

let apply_type_function params args body =
  For_copy.with_scope (fun copy_scope ->
    List.iter2
      (fun param arg ->
        For_copy.redirect_desc copy_scope param (Tsubst (arg, None)))
      params args;
    let rec copy ty =
      assert (get_level ty = generic_level);
      match get_desc ty with
      | Tsubst (ty, _) -> ty
      | Tvariant row ->
          let t = newgenstub ~scope:(get_scope ty)
            (Jkind.Builtin.any ~why:Dummy_jkind) in
          For_copy.redirect_desc copy_scope ty (Tsubst (t, None));
          let more = row_more row in
          assert (get_level more = generic_level);
          let mored = get_desc more in
          (* We must substitute in a subtle way *)
          (* Tsubst takes a tuple containing the row var and the variant *)
          let desc' =
            match mored with
            | Tsubst (_, Some ty2) ->
                (* This variant type has been already copied *)
                (* Change the stub to avoid Tlink in the new type *)
                For_copy.redirect_desc copy_scope ty (Tsubst (ty2, None));
                Tlink ty2
            | _ ->
                let more' =
                  match mored with
                    Tsubst (ty, None) -> ty
                    (* TODO: is this case possible?
                       possibly an interaction with (copy more) below? *)
                  | Tconstr _ | Tnil | Tof_kind _ ->
                      copy more
                  | Tvar _ | Tunivar _ ->
                      newgenty mored
                  |  _ -> assert false
                in
                let row =
                  match get_desc more' with (* PR#6163 *)
                    Tconstr (x,_,_) when not (is_fixed row) ->
                      let Row {fields; more; closed; name} = row_repr row in
                      create_row ~fields ~more ~closed ~name
                        ~fixed:(Some (Reified x))
                  | _ -> row
                in
                (* Register new type first for recursion *)
                For_copy.redirect_desc copy_scope more
                  (Tsubst(more', Some t));
                (* Return a new copy *)
                Tvariant (copy_row copy true row false more')
          in
          Transient_expr.set_stub_desc t desc';
          t
      | desc ->
          let t = newgenstub ~scope:(get_scope ty)
            (Jkind.Builtin.any ~why:Dummy_jkind) in
          For_copy.redirect_desc copy_scope ty (Tsubst (t, None));
          let copy_mode m = For_copy.mode_copy_generic copy_scope m in
          let desc' = copy_type_desc copy copy_mode desc in
          Transient_expr.set_stub_desc t desc';
          t
    in
    copy body)


let sort_var s var =
  let open Jkind_types.Sort in
  let assert_generic var =
    if not (is_genvar var) then
      fatal_errorf "sort_var: not generic"
  in
  let lookup_sort_map_or_create ~pre_condition ~create sort_map var =
    assert (pre_condition var);
    let id = Var.get_id var in
    match Hashtbl.find_opt sort_map id with
    | Some var -> var
    | None ->
      assert_generic var;
      let var = create () in
      Hashtbl.add sort_map id var;
      var
  in
  match s.sort_var_mapping with
  | Nothing -> var
  | Saving m ->
    lookup_sort_map_or_create
      ~pre_condition:(Fun.negate Var.is_cmi_var)
      ~create:new_genvar_for_cmi
      m var
  | Loading m ->
    lookup_sort_map_or_create
      ~pre_condition:Var.is_cmi_var
      ~create:new_genvar
      m var

let rec sort s srt =
  let open Jkind_types.Sort in
  match get_desc srt with
  | Base _ | Univar _ -> srt
  | Product sorts ->
    let sorts' = Misc.Stdlib.List.map_sharing (sort s) sorts in
    if sorts == sorts' then srt
    else of_desc (Product sorts')
  | Var var ->
    let var' = sort_var s var in
    if var == var' then srt
    else of_var var'
  | Addressable srt' ->
    let srt'' = sort s srt' in
    if srt' == srt'' then srt
    else of_desc (Addressable srt'')

let rec layout s l =
  let open Jkind_types.Layout in
  match l with
  | Any _ -> l
  | Product sorts ->
    let sorts' = Misc.Stdlib.List.map_sharing (layout s) sorts in
    if sorts == sorts' then l
    else Product sorts'
  | Sort (sort_l, ax) ->
    let sort_l' = sort s sort_l in
    if sort_l == sort_l' then l
    else Sort (sort_l', ax)
  | Addressable l' ->
    let l'' = layout s l' in
    if l' == l'' then l
    else Addressable l''
  | Box (l', ax) ->
    let l'' = layout s l' in
    if l' == l'' then l
    else Box (l'', ax)

let jkind_desc s jkind =
  match jkind.base with
  | Kconstr (p, sa, op) ->
    begin match Path.Map.find p s.jkinds with
    | exception Not_found ->
      let p' = jkind_path s p in
      if Path.compare p' p = 0 then jkind else
        { jkind with base = Kconstr (p', sa, op) }
    | Jkind_path p' -> { jkind with base = Kconstr (p', sa, op) }
    | Jkind_const { base; mod_bounds; with_bounds = No_with_bounds } ->
      let base = Jkind.Base_and_axes.apply_operator base op in
      let const =
        { base = Jkind.Base_and_axes.meet_scannable_axes base sa;
          mod_bounds = Jkind.Mod_bounds.meet mod_bounds jkind.mod_bounds;
          with_bounds = jkind.with_bounds }
      in
      Jkind.Base_and_axes.map_layout Jkind_types.Layout.of_const const
    end
  | Layout l ->
    let l' = layout s l in
    if l == l' then jkind
    else { jkind with base = Layout l' }

let jkind_const_desc s
      ({ with_bounds = No_with_bounds } as jkind : jkind_const_desc_lr) =
  match jkind.base with
  | Kconstr (p, sa, op) ->
    begin match Path.Map.find p s.jkinds with
    | exception Not_found ->
      let p' = jkind_path s p in
      if Path.compare p' p = 0 then jkind else
        { jkind with base = Kconstr (p', sa, op) }
    | Jkind_path p' -> { jkind with base = Kconstr (p', sa, op) }
    | Jkind_const { base; mod_bounds; with_bounds = No_with_bounds } ->
      let base = Jkind.Base_and_axes.apply_operator base op in
      { base = Jkind.Base_and_axes.meet_scannable_axes base sa;
        mod_bounds = Jkind.Mod_bounds.meet mod_bounds jkind.mod_bounds;
        with_bounds = jkind.with_bounds }
    end
  | Layout _ -> jkind

(* Similar to [Ctype.nondep_type_rec]. *)
let rec typexp copy_scope s ty =
  let should_duplicate_vars =
    match s.additional_action with
    | Duplicate_variables | Prepare_for_saving _ -> true
    | No_action -> false
  in
  let desc = get_desc ty in
  match desc with
    Tvar { jkind = jk } | Tunivar { jkind = jk } ->
      let desc, jkind_changed =
        let jk' = jkind copy_scope s jk in
        if jk == jk' then desc, false else
          let desc =
            match desc with
            | Tvar tv ->
              if get_level ty = generic_level
              then Tvar { tv with jkind = jk' }
              else Misc.fatal_error "Subst.typexp: weak variable copy"
            | Tunivar tv ->
              Tunivar { tv with jkind = jk' }
            | _ -> assert false
          in
          desc, true
      in
      if should_duplicate_vars || get_id ty < 0 || jkind_changed then
        let ty' =
          match s.additional_action with
          | Duplicate_variables | Prepare_for_saving _ -> newpersty desc
          | No_action -> newty2 ~level:(get_level ty) desc
        in
        For_copy.redirect_desc copy_scope ty (Tsubst (ty', None));
        ty'
      else ty
  | Tsubst (ty, _) ->
      ty
  | Tfield (m, k, _t1, _t2) when not should_duplicate_vars && m = dummy_method
      && field_kind_repr k <> Fabsent && get_level ty < generic_level ->
      (* do not copy the type of self when it is not generalized *)
      ty
(* cannot do it, since it would omit substitution
  | Tvariant row when not (static_row row) ->
      ty
*)
  | _ ->
    let tm = row_of_type ty in
    let has_fixed_row =
      not (is_Tconstr ty) && is_constr_row ~allow_ident:false tm in
    (* Make a stub *)
    let stub_jkind = Jkind.Builtin.any ~why:Dummy_jkind in
    let ty' =
      if should_duplicate_vars
      then newpersty (Tvar {name = None; jkind = stub_jkind})
      else newgenstub ~scope:(get_scope ty) stub_jkind
    in
    For_copy.redirect_desc copy_scope ty (Tsubst (ty', None));
    let desc =
      if has_fixed_row then
        match get_desc tm with (* PR#7348 *)
          Tconstr (Pdot(m,i), tl, _abbrev) ->
            let i' = String.sub i 0 (String.length i - 4) in
            Tconstr(type_path s (Pdot(m,i')), tl, ref Mnil)
        | _ -> assert false
      else match desc with
      | Tconstr (p, args, _abbrev) ->
         let args = List.map (typexp copy_scope s) args in
         begin match Path.Map.find p s.types with
         | exception Not_found -> Tconstr(type_path s p, args, ref Mnil)
         | Path _ -> Tconstr(type_path s p, args, ref Mnil)
         | Type_function { params; body } ->
            Tlink (apply_type_function params args body)
         end
      | Tpackage {pack_path; pack_cstrs} ->
          Tpackage {
            pack_path = modtype_path s pack_path;
            pack_cstrs =
              List.map (fun (n, ty) -> (n, typexp copy_scope s ty)) pack_cstrs;
          }
      | Tobject (t1, name) ->
          let t1' = typexp copy_scope s t1 in
          let name' =
            match !name with
            | None -> None
            | Some (p, tl) ->
                if to_subst_by_type_function s p
                then None
                else Some (type_path s p, List.map (typexp copy_scope s) tl)
          in
          Tobject (t1', ref name')
      | Tvariant row ->
          let more = row_more row in
          let mored = get_desc more in
          (* We must substitute in a subtle way *)
          (* Tsubst takes a tuple containing the row var and the variant *)
          begin match mored with
            Tsubst (_, Some ty2) ->
              (* This variant type has been already copied *)
              (* Change the stub to avoid Tlink in the new type *)
              For_copy.redirect_desc copy_scope ty (Tsubst (ty2, None));
              Tlink ty2
          | _ ->
              let dup =
                should_duplicate_vars || get_level more = generic_level ||
                static_row row || is_Tconstr more in
              (* Various cases for the row variable *)
              let more' =
                match mored with
                  Tsubst (ty, None) -> ty
                | Tconstr _ | Tquote _ | Tsplice _ | Tnil | Tof_kind _ ->
                    typexp copy_scope s more
                | Tunivar _ | Tvar _ ->
                    if should_duplicate_vars then newpersty mored
                    else if dup && is_Tvar more then newgenty mored
                    else more
                | _ -> assert false
              in
              (* Register new type first for recursion *)
              For_copy.redirect_desc copy_scope more
                (Tsubst (more', Some ty'));
              (* TODO: check if more' can be eliminated *)
              (* Return a new copy *)
              let row =
                copy_row (typexp copy_scope s) true row (not dup) more' in
              match row_name row with
              | Some (p, tl) ->
                  let name =
                    if to_subst_by_type_function s p then None
                    else Some (type_path s p, tl)
                  in
                  Tvariant (set_row_name row name)
              | None ->
                  Tvariant row
          end
      | Tfield(_label, kind, _t1, t2) when field_kind_repr kind = Fabsent ->
          Tlink (typexp copy_scope s t2)
      | Tarrow ((label, marg, mret), arg, ret, comm) ->
          let marg, mret =
            if get_id ty < 0 then
              For_copy.mode_copy_for_restoring copy_scope marg,
              For_copy.mode_copy_for_restoring copy_scope mret
            else
              subst_mode_duplicate_generic copy_scope s marg,
              subst_mode_duplicate_generic copy_scope s mret
          in
          let arg = typexp copy_scope s arg in
          let ret = typexp copy_scope s ret in
          let comm = copy_commu comm in
          Tarrow ((label, marg, mret), arg, ret, comm)
      | Tof_kind jk -> Tof_kind (jkind copy_scope s jk)
      | Tmod (ty, mod_bounds) ->
          Tmod (typexp copy_scope s ty, mod_bounds)
      | _ ->
        copy_type_desc (typexp copy_scope s) (fun _ -> assert false) desc
    in
    Transient_expr.set_stub_desc ty' desc;
    ty'

(* Similar to [subst_mode], but copies generic mode variable if the action is
  [Duplicate_variables] *)
and subst_mode_duplicate_generic copy_scope s mode =
  match s.additional_action with
  | Prepare_for_saving { prepare_mode; _ } ->
    prepare_mode copy_scope mode
  | Duplicate_variables ->
    For_copy.mode_copy_generic copy_scope mode
  | _ -> mode

(* Prepares modes for saving: generic mode variables are copied with negative
   id's, while weak mode variables and made into constants *)
and subst_mode copy_scope s mode =
  match s.additional_action with
  | Prepare_for_saving { prepare_mode; _ } ->
      prepare_mode copy_scope mode
  | No_action | Duplicate_variables -> mode

and jkind : 'l 'r. _ -> _ -> ('l * 'r) jkind -> ('l * 'r) jkind =
  fun copy_scope s jkind ->
  let jkind =
    match s.additional_action with
    | Prepare_for_saving { prepare_jkind; _ } ->
      prepare_jkind !location_for_jkind_check_errors jkind
    | Duplicate_variables | No_action -> jkind
  in
  (* CR-soon layouts aivaskovic: get rid of map_type_expr *)
  let jkind = Jkind.map_type_expr (typexp copy_scope s) jkind in
  let jkind_desc = jkind_desc s jkind.jkind in
  if jkind_desc == jkind.jkind then jkind
  else { jkind with jkind = jkind_desc }

(* [loc] is different than [s.loc]:
     - [s.loc] is a way for the external client of the module to indicate the
       location of the copy.
     - [loc] is internally-populated and is the location of the AST construct
       that encloses the type (and is used only in errors in the jkind check).
*)
let typexp copy_scope s loc ty =
  location_for_jkind_check_errors := loc;
  typexp copy_scope s ty

let jkind copy_scope s loc jk =
  location_for_jkind_check_errors := loc;
  jkind copy_scope s jk

(*
   Always make a copy of the type. If this is not done, type levels
   might not be correct.
*)
let type_expr s ty =
  let loc = Option.value s.loc ~default:Location.none in
  For_copy.with_scope (fun copy_scope ->
    typexp copy_scope s loc ty)

(* For idents that are guaranteed to be local/scoped, such as bound
   signature items and functor parameters. *)
let rename_ident s id =
  match s.additional_action with
  | Prepare_for_saving { prepare_ident; _ } -> prepare_ident id
  | Duplicate_variables | No_action -> Ident.rename id

(* For constructor/label idents, which may be predef (e.g. the constructors
   of [bool] or [or_null], whose declarations can appear in a substituted
   signature). Predef and global idents are kept: they cannot be renamed,
   and they carry no volatile stamp. *)
let rename_decl_ident s id =
  if Ident.is_global_or_predef id then id else rename_ident s id

let label_declaration copy_scope s l =
  {
    ld_id = rename_decl_ident s l.ld_id;
    ld_mutable = l.ld_mutable;
    ld_modalities = l.ld_modalities;
    ld_sort = l.ld_sort;
    ld_type = typexp copy_scope s l.ld_loc l.ld_type;
    ld_loc = loc s l.ld_loc;
    ld_attributes = attrs s l.ld_attributes;
    ld_uid = l.ld_uid;
  }

let constructor_argument copy_scope s ca =
  {
    ca_type = typexp copy_scope s ca.ca_loc ca.ca_type;
    ca_sort = ca.ca_sort;
    ca_loc = loc s ca.ca_loc;
    ca_modalities = ca.ca_modalities;
  }

let constructor_arguments copy_scope s = function
  | Cstr_tuple l ->
      Cstr_tuple (List.map (constructor_argument copy_scope s) l)
  | Cstr_record l ->
      Cstr_record (List.map (label_declaration copy_scope s) l)

let constructor_declaration copy_scope s c =
  {
    cd_id = rename_decl_ident s c.cd_id;
    cd_args = constructor_arguments copy_scope s c.cd_args;
    cd_res = Option.map (typexp copy_scope s c.cd_loc) c.cd_res;
    cd_loc = loc s c.cd_loc;
    cd_attributes = attrs s c.cd_attributes;
    cd_uid = c.cd_uid;
  }

let unsafe_mode_crossing copy_scope s loc
      { unsafe_mod_bounds; unsafe_with_bounds } =
  { unsafe_mod_bounds;
    unsafe_with_bounds =
      Jkind.With_bounds.map_type_expr (typexp copy_scope s loc)
        unsafe_with_bounds }

let jkind_declaration s decl =
  { jkind_loc = loc s decl.jkind_loc;
    jkind_uid = decl.jkind_uid;
    jkind_manifest = Option.map (jkind_const_desc s) decl.jkind_manifest;
    jkind_attributes = attrs s decl.jkind_attributes;
  }

let rec type_declaration' copy_scope s decl =
  let unsafe_mode_crossing =
    Option.map (unsafe_mode_crossing copy_scope s decl.type_loc)
  in
  { type_params = List.map (typexp copy_scope s decl.type_loc) decl.type_params;
    type_arity = decl.type_arity;
    type_kind =
      begin match decl.type_kind with
        Type_abstract r -> Type_abstract r
      | Type_variant (cstrs, rep, umc) ->
          Type_variant (List.map (constructor_declaration copy_scope s) cstrs,
                        rep,
                        unsafe_mode_crossing umc)
      | Type_record(lbls, rep, umc) ->
          Type_record (List.map (label_declaration copy_scope s) lbls,
                       rep,
                       unsafe_mode_crossing umc)
      | Type_record_unboxed_product(lbls, rep, umc) ->
          Type_record_unboxed_product
            (List.map (label_declaration copy_scope s) lbls,
             rep,
             unsafe_mode_crossing umc)
      | Type_open -> Type_open
      end;
    type_manifest =
      begin
        match decl.type_manifest with
          None -> None
        | Some ty -> Some(typexp copy_scope s decl.type_loc ty)
      end;
    type_jkind = jkind copy_scope s decl.type_loc decl.type_jkind;
    type_ikind = (
      (* Preserve constructor ikinds via [s.types] (path rename or identity-env
         inlined type functions), avoiding Env. *)
      let lookup_type (path : Path.t) :
          Ikind_substitution.type_lookup_result =
        match Path.Map.find_opt path s.types with
        | Some (Path p) -> Lookup_path p
        | Some (Type_function { params; body }) ->
          let body = apply_type_function params params body in
          Lookup_type_fun (params, body)
        | None -> (
          (* Mirror [type_path]: even without an explicit replacement, rename
             via module path rewriting if the path changes. *)
          let path' = type_path s path in
          if Path.same path path'
          then Lookup_identity
          else Lookup_path path')
      in
      let lookup_jkind (path : Path.t) :
          Ikind_substitution.jkind_lookup_result =
        match Path.Map.find_opt path s.jkinds with
        | Some (Jkind_path p) -> Lookup_jkind_path p
        | Some (Jkind_const jk) -> Lookup_jkind_const jk
        | None ->
          let path' = jkind_path s path in
          if Path.same path path'
          then Lookup_jkind_identity
          else Lookup_jkind_path path'
      in
      !Ikind_substitution.substitute_decl_ikind_with_lookup
        ~lookup_type ~lookup_jkind decl.type_ikind
    );
    type_private = decl.type_private;
    type_variance = decl.type_variance;
    type_separability = decl.type_separability;
    type_is_newtype = false;
    type_expansion_scope = Btype.lowest_level;
    type_loc = loc s decl.type_loc;
    type_attributes = attrs s decl.type_attributes;
    type_unboxed_default = decl.type_unboxed_default;
    type_uid = decl.type_uid;
    type_unboxed_version =
      Option.map (type_declaration' copy_scope s) decl.type_unboxed_version;
  }

let type_declaration s decl =
  For_copy.with_scope (fun copy_scope -> type_declaration' copy_scope s decl)

let class_signature copy_scope s loc sign =
  { csig_self = typexp copy_scope s loc sign.csig_self;
    csig_self_row = typexp copy_scope s loc sign.csig_self_row;
    csig_vars =
      Vars.map
        (function (m, v, t) -> (m, v, typexp copy_scope s loc t))
        sign.csig_vars;
    csig_meths =
      Meths.map
        (function (p, v, t) -> (p, v, typexp copy_scope s loc t))
        sign.csig_meths;
  }

let rec class_type copy_scope s cty =
  let loc = Option.value s.loc ~default:Location.none in
  match cty with
  | Cty_constr (p, tyl, cty) ->
      let p' = type_path s p in
      let tyl' = List.map (typexp copy_scope s loc) tyl in
      let cty' = class_type copy_scope s cty in
      Cty_constr (p', tyl', cty')
  | Cty_signature sign ->
      Cty_signature (class_signature copy_scope s loc sign)
  | Cty_arrow (l, ty, cty) ->
      Cty_arrow (l, typexp copy_scope s loc ty, class_type copy_scope s cty)

let class_declaration' copy_scope s decl =
  { cty_params = List.map (typexp copy_scope s decl.cty_loc) decl.cty_params;
    cty_variance = decl.cty_variance;
    cty_type = class_type copy_scope s decl.cty_type;
    cty_path = type_path s decl.cty_path;
    cty_new =
      begin match decl.cty_new with
      | None    -> None
      | Some ty -> Some (typexp copy_scope s decl.cty_loc ty)
      end;
    cty_loc = loc s decl.cty_loc;
    cty_attributes = attrs s decl.cty_attributes;
    cty_uid = decl.cty_uid;
  }

let class_declaration s decl =
  For_copy.with_scope (fun copy_scope -> class_declaration' copy_scope s decl)

let cltype_declaration' copy_scope s decl =
  { clty_params = List.map (typexp copy_scope s decl.clty_loc) decl.clty_params;
    clty_variance = decl.clty_variance;
    clty_type = class_type copy_scope s decl.clty_type;
    clty_path = type_path s decl.clty_path;
    clty_hash_type = type_declaration' copy_scope s decl.clty_hash_type ;
    clty_loc = loc s decl.clty_loc;
    clty_attributes = attrs s decl.clty_attributes;
    clty_uid = decl.clty_uid;
  }

let cltype_declaration s decl =
  For_copy.with_scope (fun copy_scope -> cltype_declaration' copy_scope s decl)

let class_type s cty =
  For_copy.with_scope (fun copy_scope -> class_type copy_scope s cty)


let extension_constructor' copy_scope s ext =
  { ext_type_path = type_path s ext.ext_type_path;
    ext_type_params =
      List.map (typexp copy_scope s ext.ext_loc) ext.ext_type_params;
    ext_args = constructor_arguments copy_scope s ext.ext_args;
    ext_shape = ext.ext_shape;
    ext_constant = ext.ext_constant;
    ext_ret_type =
      Option.map (typexp copy_scope s ext.ext_loc) ext.ext_ret_type;
    ext_private = ext.ext_private;
    ext_attributes = attrs s ext.ext_attributes;
    ext_loc = begin match s.additional_action with
      | Prepare_for_saving _ | Duplicate_variables -> Location.none
      | No_action -> ext.ext_loc
    end;
    ext_uid = ext.ext_uid;
  }

let extension_constructor s ext =
  For_copy.with_scope
    (fun copy_scope -> extension_constructor' copy_scope s ext)


(* For every binding k |-> d of m1, add k |-> f d to m2
   and return resulting merged map. *)
let merge_path_maps f m1 m2 =
  Path.Map.fold (fun k d accu -> Path.Map.add k (f d) accu) m1 m2

let merge_type_path_maps (f : type_replacement -> type_replacement)  m1 m2 =
  Path.Map.fold
    (fun k d accu ->
      if Path.is_unboxed_version k then
        accu
      else
        add_type_replacement accu k (f d))
    m1 m2

let keep_latest_loc l1 l2 =
  match l2 with
  | None -> l1
  | Some _ -> l2

let type_replacement s = function
  | Path p -> Path (type_path s p)
  | Type_function { params; body } ->
    let loc = Option.value s.loc ~default:Location.none in
    For_copy.with_scope (fun copy_scope ->
     let params = List.map (typexp copy_scope s loc) params in
     let body = typexp copy_scope s loc body in
     Type_function { params; body })

let jkind_replacement s = function
  | Jkind_path p -> Jkind_path (jkind_path s p)
  | Jkind_const jk -> Jkind_const (jkind_const_desc s jk)

type scoping =
  | Keep
  | Make_local
  | Rescope of int

module Wrap : sig
  type subst = t
  type 'a t

  val of_value : 'a -> 'a t
  val of_lazy : 'a Lazy.t -> 'a t
  val force : (scoping -> subst -> 'a -> 'a) -> 'a t -> 'a
  val substitute :
    compose:(subst -> subst -> subst) -> scoping -> subst -> 'a t -> 'a t
end = struct
  type subst = t

  (* We are lazy twice here - firstly, in converting an underlying type to Subst.Lazy.* and
     then, in applying the substitution which we try to accumulate. Note that there is a
     difference between not applying a substitution at all and applying an identity
     substitution as the latter renames - hence the option. *)
  type 'a t = ((scoping * subst) option * 'a Lazy.t, 'a) Lazy_backtrack.t

  let of_value = Lazy_backtrack.create_forced
  let of_lazy x = Lazy_backtrack.create (None, x)

  let substitute ~compose scoping s x =
    match Lazy_backtrack.get_contents x with
    | Left (None, x) ->
      Lazy_backtrack.create (Some (scoping, s), x)
    | Left (Some (scoping', s'), x) ->
        let scoping =
          match scoping', scoping with
          | sc, Keep -> sc
          | _, (Make_local|Rescope _) -> scoping
        in
        let s = compose s' s in
        Lazy_backtrack.create (Some (scoping, s), x)
    | Right x ->
        Lazy_backtrack.create (Some (scoping, s), Lazy.from_val x)

  let force f = Lazy_backtrack.force (fun (s, x) ->
    let x = Lazy.force x in
    match s with
    | Some (scoping, s) -> f scoping s x
    | None -> x)
end

module Lazy_types = Types.Make_wrapped(Wrap)
open Lazy_types

let rename_bound_idents scoping s sg =
  let rename =
    let open Ident in
    match scoping with
    | Keep -> (fun id -> create_scoped ~scope:(scope id) (name id))
    | Make_local -> rename_ident s
    | Rescope scope -> (fun id -> create_scoped ~scope (name id))
  in
  let rename_item id =
    let n = Ident.name id in
    let n' = item_name s n in
    if n == n' then rename id
    else
      match scoping with
      | Keep -> Ident.create_scoped ~scope:(Ident.scope id) n'
      | Make_local -> Ident.create_local n'
      | Rescope scope -> Ident.create_scoped ~scope n'
  in
  let rec rename_bound_idents s values sg = function
    | [] -> sg, add_values values s
    | Sig_type(id, td, rs, vis) :: rest ->
        let id' = rename_item id in
        rename_bound_idents
          (add_type id (Pident id') s)
          values
          (Sig_type(id', td, rs, vis) :: sg)
          rest
    | Sig_module(id, pres, md, rs, vis, ment) :: rest ->
        let id' = rename id in
        rename_bound_idents
          (add_module id (Pident id') s)
          values
          (Sig_module (id', pres, md, rs, vis, ment) :: sg)
          rest
    | Sig_modtype(id, mtd, vis) :: rest ->
        let id' = rename_item id in
        rename_bound_idents
          (add_modtype id (Pident id') s)
          values
          (Sig_modtype(id', mtd, vis) :: sg)
          rest
    | Sig_class(id, cd, rs, vis) :: rest ->
        (* cheat and pretend they are types cf. PR#6650 *)
        let id' = rename id in
        rename_bound_idents
          (add_type id (Pident id') s)
          values
          (Sig_class(id', cd, rs, vis) :: sg)
          rest
    | Sig_class_type(id, ctd, rs, vis) :: rest ->
        (* cheat and pretend they are types cf. PR#6650 *)
        let id' = rename id in
        rename_bound_idents
          (add_type id (Pident id') s)
          values
          (Sig_class_type(id', ctd, rs, vis) :: sg)
          rest
    | Sig_value(id, vd, vis) :: rest ->
        (* scope doesn't matter for value identifiers. *)
        let id' = rename_ident s id in
        rename_bound_idents s
          ((id, Pident id') :: values)
          (Sig_value(id', vd, vis) :: sg)
          rest
    | Sig_typext(id, ec, es, vis) :: rest ->
        let id' = rename id in
        rename_bound_idents s values (Sig_typext(id',ec,es,vis) :: sg) rest
    | Sig_jkind (id, jkd, vis) :: rest ->
        let id' = rename id in
        rename_bound_idents
          (add_jkind id (Pident id') s)
          values
          (Sig_jkind(id', jkd, vis) :: sg)
          rest
  in
  rename_bound_idents s [] [] sg

module To_lazy = Types.Map_wrapped(Types)(Lazy_types)

let to_lazy =
  let map_signature m sg =
    lazy (List.map (To_lazy.signature_item m) sg) |> Wrap.of_lazy
  in
  let map_type_expr _ = Wrap.of_value in
  let map_value_description _ (vd : Types.value_description) =
    Lazy_types.{
      val_type = Wrap.of_value vd.val_type;
      val_lpoly = Wrap.of_value vd.val_lpoly;
      val_modalities = vd.val_modalities;
      val_kind = vd.val_kind;
      val_zero_alloc = vd.val_zero_alloc;
      val_attributes = vd.val_attributes;
      val_loc = vd.val_loc;
      val_uid = vd.val_uid;
    }
  in
  To_lazy.{map_signature; map_type_expr; map_value_description}

let lazy_value_description = To_lazy.value_description to_lazy
let lazy_module_decl = To_lazy.module_declaration to_lazy
let lazy_functor_parameter = To_lazy.functor_parameter to_lazy
let lazy_modtype = To_lazy.module_type to_lazy
let lazy_modtype_decl = To_lazy.modtype_declaration to_lazy
let lazy_signature_item = To_lazy.signature_item to_lazy

module From_lazy = Types.Map_wrapped(Lazy_types)(Types)

let force_type_expr ty = Wrap.force (fun _ s ty ->
  let loc = Option.value s.loc ~default:Location.none in
  For_copy.with_scope (fun copy_scope -> typexp copy_scope s loc ty)) ty

let force_lpoly lpoly = Wrap.force (fun _ s lpoly ->
  (* CR-someday zqian: maybe subst should work for [pending] as well. *)
  let vars = Types.Lpoly.get_exn lpoly in
  let vars = List.map (sort_var s) vars in
  Types.Lpoly.determined vars) lpoly

let rec subst_lazy_value_description s descr =
  let val_modalities =
    match s.additional_action with
    | Prepare_for_saving { prepare_modality; _ } ->
        prepare_modality descr.val_modalities
    | _ -> descr.val_modalities
  in
  { val_type = Wrap.substitute ~compose Keep s descr.val_type;
    val_modalities;
    val_kind = descr.val_kind;
    val_lpoly = Wrap.substitute ~compose Keep s descr.val_lpoly;
    val_loc = loc s descr.val_loc;
    val_zero_alloc =
      (* When saving a cmi file, we replace zero_alloc variables with constants.
         This is necessary because users of the library can't change the
         zero_alloc check that was done on functions in it, and safe because all
         type inference is done by the time we write the cmi file (and anyway
         additional inference steps could only cause the funtion to get checked
         more strictly than the signature indicates, which is sound). *)
     (match s.additional_action with
      | Prepare_for_saving _ ->
        Zero_alloc.create_const (Zero_alloc.get descr.val_zero_alloc)
      | _ -> descr.val_zero_alloc);
    val_attributes = attrs s descr.val_attributes;
    val_uid = descr.val_uid;
  }

and subst_lazy_module_decl copy_scope scoping s md =
  let md_type = subst_lazy_modtype copy_scope scoping s md.md_type in
  let md_modalities =
    match s.additional_action with
    | Prepare_for_saving { prepare_modality; _ } ->
        prepare_modality md.md_modalities
    | _ -> md.md_modalities
  in
  { md_type;
    md_modalities;
    md_attributes = attrs s md.md_attributes;
    md_loc = loc s md.md_loc;
    md_uid = md.md_uid }

and subst_lazy_modtype copy_scope scoping s = function
  | Mty_ident p ->
      begin match Path.Map.find p s.modtypes with
       | mty -> lazy_modtype mty
       | exception Not_found ->
          begin match p with
          | Pident _ -> Mty_ident p
          | Pdot(p, n) ->
             Mty_ident(Pdot(module_path s p, n))
          | Papply _ | Pextra_ty _ ->
             fatal_error "Subst.modtype"
          end
      end
  | Mty_signature sg ->
      Mty_signature(subst_lazy_signature scoping s sg)
  | Mty_functor(Unit, res, mres, st) ->
      Mty_functor(Unit, subst_lazy_modtype copy_scope scoping s res,
                  subst_mode copy_scope s mres, st)
  | Mty_functor(Named (None, arg, marg), res, mres, st) ->
      Mty_functor(Named (None, subst_lazy_modtype copy_scope scoping s arg,
                        subst_mode copy_scope s marg),
                  subst_lazy_modtype copy_scope scoping s res,
                  subst_mode copy_scope s mres, st)
  | Mty_functor(Named (Some id, arg, marg), res, mres, st) ->
      let id' = rename_ident s id in
      Mty_functor(Named (Some id',
                        subst_lazy_modtype copy_scope scoping s arg,
                        subst_mode copy_scope s marg),
                  subst_lazy_modtype copy_scope scoping
                    (add_module id (Pident id') s) res,
                  subst_mode copy_scope s mres, st)
  | Mty_alias p ->
      Mty_alias (module_path s p)
  | Mty_strengthen (mty, p, a) ->
      Mty_strengthen (subst_lazy_modtype copy_scope scoping s mty,
                      module_path s p, a)

and subst_lazy_modtype_decl copy_scope scoping s mtd =
  { mtd_type =
      Option.map (subst_lazy_modtype copy_scope scoping s) mtd.mtd_type;
    mtd_attributes = attrs s mtd.mtd_attributes;
    mtd_loc = loc s mtd.mtd_loc;
    mtd_uid = mtd.mtd_uid }

and subst_lazy_signature scoping s sg =
  Wrap.substitute ~compose scoping s sg

and force_signature_once sg =
  Wrap.force force_signature_once' sg

and force_signature_once' scoping s sg =
  (* Components of signature may be mutually recursive (e.g. type declarations
     or class and type declarations), so first build global renaming
     substitution... *)
  let (sg', s') = rename_bound_idents scoping s sg in
  (* ... then apply it to each signature component in turn *)
  For_copy.with_scope (fun copy_scope ->
    List.rev_map (subst_lazy_signature_item' copy_scope scoping s') sg'
  )

and subst_lazy_signature_item' copy_scope scoping s comp =
  match comp with
    Sig_value(id, d, vis) ->
      Sig_value(id, subst_lazy_value_description s d, vis)
  | Sig_type(id, d, rs, vis) ->
      Sig_type(id, type_declaration' copy_scope s d, rs, vis)
  | Sig_typext(id, ext, es, vis) ->
      Sig_typext(id, extension_constructor' copy_scope s ext, es, vis)
  | Sig_module(id, pres, d, rs, vis, ment) ->
      Sig_module(id, pres,
                 subst_lazy_module_decl copy_scope scoping s d, rs, vis, ment)
  | Sig_modtype(id, d, vis) ->
      Sig_modtype(id, subst_lazy_modtype_decl copy_scope scoping s d, vis)
  | Sig_class(id, d, rs, vis) ->
      Sig_class(id, class_declaration' copy_scope s d, rs, vis)
  | Sig_class_type(id, d, rs, vis) ->
      Sig_class_type(id, cltype_declaration' copy_scope s d, rs, vis)
  | Sig_jkind(id, d, vis) ->
      Sig_jkind(id, jkind_declaration s d, vis)

and modtype scoping s t =
  For_copy.with_scope (fun copy_scope ->
    t |> lazy_modtype |> subst_lazy_modtype copy_scope scoping s)
  |> force_modtype

(* Composition of substitutions:
     apply (compose s1 s2) x = apply s2 (apply s1 x) *)

and compose s1 s2 =
  if s1 == identity then s2 else
  if s2 == identity then s1 else
  match s2.last_compose with
  | Some (t,s) when t == s1 -> s
  | _ ->
      let s =
        { types = merge_type_path_maps (type_replacement s2) s1.types s2.types;
          modules = merge_path_maps (module_path s2) s1.modules s2.modules;
          modtypes = merge_path_maps (modtype Keep s2) s1.modtypes s2.modtypes;
          jkinds = merge_path_maps (jkind_replacement s2) s1.jkinds s2.jkinds;
          values = Values.compose s1.values s2.modules s2.values;
          additional_action = begin
            match s1.additional_action, s2.additional_action with
            | action, No_action | No_action, action -> action
            | Duplicate_variables, Duplicate_variables -> Duplicate_variables

            (* Preparing for saving runs a superset of the things involved with
               copying variables, so we prefer that if composing substitutions.
            *)
            | (Prepare_for_saving _ as prepare), Duplicate_variables
            | Duplicate_variables, (Prepare_for_saving _ as prepare)
                -> prepare

            | Prepare_for_saving _, Prepare_for_saving _ ->
              fatal_error
                "compose: composing Prepare_for_saving and Prepare_for_saving"
          end;
          sort_var_mapping = begin
            match s1.sort_var_mapping, s2.sort_var_mapping with
            | action, Nothing | Nothing, action -> action
            | Loading _, Loading _ ->
              fatal_error "compose: composing Loading and Loading"
            | Saving _ , Saving _ ->
              fatal_error "compose: composing Saving and Saving"
            | Saving _, Loading _
            | Loading _, Saving _ ->
              fatal_error "compose: composing Saving and Loading"
          end;
          loc = keep_latest_loc s1.loc s2.loc;
          item_names = s1.item_names @ s2.item_names;
          last_compose = None
        }
      in
      s2.last_compose <- Some (s1,s); s

and from_lazy =
  let map_signature m sg =
    let items = force_signature_once sg in
    List.map (From_lazy.signature_item m) items
  in
  let map_type_expr _ = force_type_expr in
  let map_value_description _ (vd : Lazy_types.value_description) =
    Types.{
      val_type = force_type_expr vd.val_type;
      val_lpoly = force_lpoly vd.val_lpoly;
      val_modalities = vd.val_modalities;
      val_kind = vd.val_kind;
      val_zero_alloc = vd.val_zero_alloc;
      val_attributes = vd.val_attributes;
      val_loc = vd.val_loc;
      val_uid = vd.val_uid;
    }
  in
  From_lazy.{map_signature; map_type_expr; map_value_description}

and force_value_description vd = From_lazy.value_description from_lazy vd
and force_module_decl d = From_lazy.module_declaration from_lazy d
and force_functor_parameter x = From_lazy.functor_parameter from_lazy x
and force_modtype x = From_lazy.module_type from_lazy x
and force_modtype_decl x = From_lazy.modtype_declaration from_lazy x
and force_signature_item x = From_lazy.signature_item from_lazy x
and force_signature x = From_lazy.signature from_lazy x

let subst_lazy_signature_item scoping s comp =
  For_copy.with_scope
    (fun copy_scope -> subst_lazy_signature_item' copy_scope scoping s comp)

module Lazy = struct
  include Lazy_types

  let of_value x = Wrap.of_value x
  let of_lazy = Wrap.of_lazy
  let substitute s = Wrap.substitute ~compose Keep s

  let of_module_decl = lazy_module_decl
  let of_modtype = lazy_modtype
  let of_modtype_decl = lazy_modtype_decl
  let of_signature sg = Wrap.of_lazy (lazy (List.map lazy_signature_item sg))
  let of_signature_item = lazy_signature_item
  let of_functor_parameter = lazy_functor_parameter
  let of_value_description = lazy_value_description

  let module_decl scoping s md =
    For_copy.with_scope (fun copy_scope ->
      subst_lazy_module_decl copy_scope scoping s md)
  let modtype scoping s mty =
    For_copy.with_scope (fun copy_scope ->
      subst_lazy_modtype copy_scope scoping s mty)
  let modtype_decl scoping s mtd =
    For_copy.with_scope (fun copy_scope ->
      subst_lazy_modtype_decl copy_scope scoping s mtd)
  let signature = subst_lazy_signature
  let signature_item = subst_lazy_signature_item
  let value_description = subst_lazy_value_description

  let force_module_decl = force_module_decl
  let force_modtype = force_modtype
  let force_modtype_decl = force_modtype_decl
  let force_signature = force_signature
  let force_signature_once = force_signature_once
  let force_signature_item = force_signature_item
  let force_functor_parameter = force_functor_parameter
  let force_value_description = force_value_description
  let force_type_expr = force_type_expr
  let force_lpoly = force_lpoly
end

let signature sc s sg =
  Lazy.(sg |> of_signature |> signature sc s |> force_signature)

let signature_item sc s comp =
  Lazy.(comp|> of_signature_item |> signature_item sc s |> force_signature_item)

let modtype_declaration sc s decl =
  Lazy.(decl |> of_modtype_decl |> modtype_decl sc s |> force_modtype_decl)

let module_declaration scoping s decl =
  Lazy.(decl |> of_module_decl |> module_decl scoping s |> force_module_decl)

module Unsafe = struct

  type t = unsafe subst
  type error = Fcm_type_substituted_away of Path.t * Types.module_type

  let add_modtype_path = add_modtype_gen
  let add_modtype id mty s = add_modtype_path (Pident id) mty s
  let add_type_path id p s =
    { s with types = Path.Map.add id (Path p) s.types; last_compose = None }
  let add_type_function id ~params ~body s =
    let types =
      add_type_replacement s.types id (Type_function { params; body })
    in
    { s with types; last_compose = None }
  let add_module_path id p s =
    { s with modules = Path.Map.add id p s.modules; last_compose = None }
  let add_jkind_path id p s =
    { s with jkinds = Path.Map.add id (Jkind_path p) s.jkinds;
             last_compose = None }
  let add_jkind id jk s =
    { s with jkinds = Path.Map.add id (Jkind_const jk) s.jkinds;
             last_compose = None }

  let wrap f : _ result = match f () with
    | x -> Ok x
    | exception Module_type_path_substituted_away (p,mty) ->
        Error (Fcm_type_substituted_away (p,mty))

  let signature_item sc s comp = wrap (fun () -> signature_item sc s comp)
  let signature sc s comp = wrap (fun () -> signature sc s comp )
  let compose s1 s2 = wrap (fun () -> compose s1 s2)
  let type_declaration s t = wrap (fun () -> type_declaration s t)

end

let value_description s descr =
  Lazy.(descr |> of_value_description |> value_description s |> force_value_description)

(* Error report *)
open Format_doc

let report_error ppf = function
  | Unconstrained_jkind_variable ->
      fprintf ppf
        "Unconstrained layout variable detected when saving artifacts of \
         compilation to disk.@ Please report this error to \
         the Jane Street compilers team.@ "

let () =
  Location.register_error_of_exn
    (function
      | Error (loc, err) ->
          Some (Location.error_of_printer ~loc report_error err)
      | _ ->
          None
    )
