(**************************************************************************)
(*                                                                        *)
(*                                 OCaml                                  *)
(*                                                                        *)
(*  Xavier Leroy and Jerome Vouillon, projet Cristal, INRIA Rocquencourt  *)
(*                                                                        *)
(*   Copyright 1996 Institut National de Recherche en Informatique et     *)
(*     en Automatique.                                                    *)
(*                                                                        *)
(*   All rights reserved.  This file is distributed under the terms of    *)
(*   the GNU Lesser General Public License version 2.1, with the          *)
(*   special exception on linking described in the file LICENSE.          *)
(*                                                                        *)
(**************************************************************************)

(* Compute a spanning tree representation of types *)

module Std_map = Map
module Std_set = Set

open Misc
open Ctype
open Longident
open Path
open Asttypes
open Types
open Btype
open Outcometree
open Mode

module String = Misc.Stdlib.String
module Int = Misc.Stdlib.Int
module Sig_component_kind = Shape.Sig_component_kind
module Style = Misc.Style

(* Note [When to print jkind annotations]
   ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
   Jkind annotations are only occasionally necessary to write
   (compilation can often infer jkinds), so when should we print
   them? This Note addresses all the cases.

   Case (C1). The jkind on a type declaration, like
   [type 'a t : <<this one>> = ...].

   We print the jkind when it cannot be inferred from the rest of what is
   printed. Specifically, we print the user-written jkind in any of these
   cases:

   (C1.1) The type declaration is abstract, has no manifest (i.e.,
   it's written without any [=]-signs), and the annotation is not
   equivalent to value.

   In this case, there is no way to know the jkind without the annotation.

   (C1.2) The type has unsafe mode crossings. In this case, the jkind is
   overridden by the user rather than being inferred from the definition.

   Case (C2). The jkind on a type parameter to a type, like
   [type ('a : <<this one>>) t = ...].

   This jkind is printed if both of the following are true:

   (C2.1) The jkind is something other than the default [value].
   (* CR layouts reisenberg: update when the default changes *)

   (C2.2) The variable has no constraints on it. (If there is a constraint,
   the constraint determines the jkind, so printing the jkind is
   redundant.)

   We *could*, in theory, print this only when it cannot be inferred.
   But this amounts to repeating inference. The heuristic also runs into
   trouble when considering the possibility of a recursive type. So, in
   order to keep the pretty-printer simple, we just always print the
   (non-default) annotation.

   Another design possibility is to pass in verbosity level as some kind
   of flag.

   Case (C3). The jkind on a universal type variable, like
   [val f : ('a : <<this one>>). 'a -> 'a].

   We should print this jkind annotation whenever it is neither the
   default [value] nor an unfilled sort variable. (But see (X1) below.)
   (* CR layouts reisenberg: update when the default changes *)
   This is a challenge, though, because the type in a [val] does not
   explicitly quantify its free variables. So we must collect the free
   variables ([extract_qtvs], used also in a number of other places we do
   quantification, e.g. gadt-syntax constructors), look to see whether any
   have interesting jkinds ([tree_of_qtvs]), and print the whole set of
   variables if any of them do ([zap_qtvs_if_boring]).

   Exception (X1). When we are still in the process of inferring a type,
   there may be an unfilled sort variable. Here is an example:

   {[
      module M : sig
        val f : int -> bool -> char
      end = struct
        let f true _ = ()
      end
   ]}

   The problem is that [f]'s first parameter is conflicted between being
   [int] and [bool]. But the second parameter in the [struct] will have
   type ['a : <<sort variable>>]. We generally do not want to print this,
   however, and so we don't -- except when [-verbose-types] is set.

   We imagine that merlin, when run verbosely, will set [-verbose-types].
   This will allow an informative type to be printed for e.g. [let f x = x],
   which can work with any sort.
*)

(* Print a long identifier *)

module Fmt = Format_doc
open Format_doc

(* Print an identifier avoiding name collisions *)

module Out_name = struct
  let create x = { printed_name = x }
  let print x = x.printed_name
  let set out_name x = out_name.printed_name <- x
end

(** Some identifiers may require hiding when printing *)
type bound_ident = { hide:bool; ident:Ident.t }

(* printing environment for path shortening and naming *)
let printing_env = ref Env.empty

(* When printing, it is important to only observe the
   current printing environment, without reading any new
   cmi present on the file system *)
let in_printing_env f = Env.without_cmis f !printing_env

let human_unique n id = Printf.sprintf "%s/%d" (Ident.name id) n

 type namespace = Sig_component_kind.t =
    | Value
    | Type
    | Constructor
    | Label
    | Unboxed_label
    | Module
    | Module_type
    | Extension_constructor
    | Class
    | Class_type
    | Jkind
    | Law


module Namespace = struct

  let id = function
    | Type -> 0
    | Module -> 1
    | Module_type -> 2
    | Class -> 3
    | Class_type -> 4
    | Extension_constructor | Constructor | Label ->
      (* we do not handle those component *)
      5
    | Unboxed_label -> 6
    | Jkind -> 7
    | Value -> 8
    | Law -> 9

  let size = 1 + id Law


  let pp ppf x =
    Fmt.pp_print_string ppf (Shape.Sig_component_kind.to_string x)

  (** The two functions below should never access the filesystem,
      and thus use {!in_printing_env} rather than directly
      accessing the printing environment *)
  let lookup =
    let to_lookup f lid = fst @@ in_printing_env (f (Lident lid)) in
    function
    | Some Type -> to_lookup Env.find_type_by_name
    | Some Module -> to_lookup Env.find_module_by_name_lazy
    | Some Module_type -> to_lookup Env.find_modtype_by_name_lazy
    | Some Class -> to_lookup Env.find_class_by_name
    | Some Class_type -> to_lookup Env.find_cltype_by_name
    | Some Jkind -> to_lookup Env.find_jkind_by_name
    | Some Value -> to_lookup Env.find_value_by_name
    | None
    | Some(Extension_constructor|Constructor|Label|Unboxed_label|Law) ->
         fun _ -> raise Not_found

  let location namespace id =
    let path = Path.Pident id in
    try Some (
        match namespace with
        | Some Type -> (in_printing_env @@ Env.find_type path).type_loc
        | Some Module -> (in_printing_env @@ Env.find_module_lazy path).md_loc
        | Some Module_type ->
          (in_printing_env @@ Env.find_modtype_lazy path).mtd_loc
        | Some Class -> (in_printing_env @@ Env.find_class path).cty_loc
        | Some Class_type -> (in_printing_env @@ Env.find_cltype path).clty_loc
        | Some Jkind -> (in_printing_env @@ Env.find_jkind path).jkind_loc
        | Some Value -> (in_printing_env @@ Env.find_value path).val_loc
        | Some (Extension_constructor|Constructor|Label|Unboxed_label|Law)
        | None ->
            Location.none
      ) with Not_found -> None

  let best_class_namespace = function
    | Papply _ | Pdot _ -> Some Module
    | Pextra_ty _ -> assert false (* Only in type path *)
    | Pident c ->
        match location (Some Class) c with
        | Some _ -> Some Class
        | None -> Some Class_type

end

(** {2 Ident conflicts printing}

  Ident conflicts arise when multiple {!Ident.t}s are attributed the same name.
  The following module stores the global conflict references and provides the
  printing functions for explaining the source of the conflicts.
*)
module Ident_conflicts = struct
  module M = String.Map
  type explanation =
    { kind: namespace; name:string; root_name:string; location:Location.t}
  let explanations = ref M.empty
  let collect_explanation namespace n id =
    let name = human_unique n id in
    let root_name = Ident.name id in
    if not (M.mem name !explanations) then
      match Namespace.location (Some namespace) id with
      | None -> ()
      | Some location ->
          let explanation = { kind = namespace; location; name; root_name } in
          explanations := M.add name explanation !explanations

  let pp_explanation ppf r=
    Fmt.fprintf ppf "@[<v 2>%a:@,Definition of %s %a@]"
      (Location.Doc.loc ~capitalize_first:true) r.location
      (Sig_component_kind.to_string r.kind)
      Style.inline_code r.name

  let print_located_explanations ppf l =
    Fmt.fprintf ppf "@[<v>%a@]"
      (Fmt.pp_print_list pp_explanation) l

  let reset () = explanations := M.empty
  let list_explanations () =
    let c = !explanations in
    reset ();
    c |> M.bindings |> List.map snd |> List.sort Stdlib.compare


  let print_toplevel_hint ppf l =
    let conj ppf () = Fmt.fprintf ppf " and@ " in
    let pp_namespace_plural ppf n = Fmt.fprintf ppf "%as" Namespace.pp n in
    let root_names = List.map (fun r -> r.kind, r.root_name) l in
    let unique_root_names = List.sort_uniq Stdlib.compare root_names in
    let submsgs = Array.make Namespace.size [] in
    let () = List.iter (fun (n,_ as x) ->
        submsgs.(Namespace.id n) <- x :: submsgs.(Namespace.id n)
      )  unique_root_names in
    let pp_submsg ppf names =
      match names with
      | [] -> ()
      | [namespace, a] ->
          Fmt.fprintf ppf
        "@,\
         @[<2>@{<hint>Hint@}: The %a %a has been defined multiple times@ \
         in@ this@ toplevel@ session.@ \
         Some toplevel values still refer to@ old@ versions@ of@ this@ %a.\
         @ Did you try to redefine them?@]"
        Namespace.pp namespace
        Style.inline_code a Namespace.pp namespace
      | (namespace, _) :: _ :: _ ->
        Fmt.fprintf ppf
        "@,\
         @[<2>@{<hint>Hint@}: The %a %a have been defined multiple times@ \
         in@ this@ toplevel@ session.@ \
         Some toplevel values still refer to@ old@ versions@ of@ those@ %a.\
         @ Did you try to redefine them?@]"
        pp_namespace_plural namespace
        Fmt.(pp_print_list ~pp_sep:conj Style.inline_code)
        (List.map snd names)
        pp_namespace_plural namespace in
    Array.iter (pp_submsg ppf) submsgs

  let err_msg () =
    let ltop, l =
      (* isolate toplevel locations, since they are too imprecise *)
      let from_toplevel a =
        a.location.Location.loc_start.Lexing.pos_fname = "//toplevel//" in
      List.partition from_toplevel (list_explanations ())
    in
    match l, ltop with
    | [], [] -> None
    | _  ->
        Some
          (Fmt.doc_printf "%a%a"
             print_located_explanations l
             print_toplevel_hint ltop
          )
  let err_print ppf = Option.iter Fmt.(fprintf ppf "@,%a" pp_doc) (err_msg ())

  let exists () = M.cardinal !explanations >0
end

module Ident_names = struct

module M = String.Map
module S = String.Set

let enabled = ref true
let enable b = enabled := b

(** Name mapping *)
type mapping =
  | Need_unique_name of int Ident.Map.t
  (** The same name has already been attributed to multiple types.
      The [map] argument contains the specific binding time attributed to each
      types.
  *)
  | Uniquely_associated_to of Ident.t * out_name
  (** For now, the name [Ident.name id] has been attributed to [id],
      [out_name] is used to expand this name if a conflict arises
      at a later point
  *)
  | Associated_to_pervasives of out_name
  (** [Associated_to_pervasives out_name] is used when the item
      [Stdlib.$name] has been associated to the name [$name].
      Upon a conflict, this name will be expanded to ["Stdlib." ^ name ] *)

let hid_start = 0

let add_hid_id id map =
  let new_id = 1 + Ident.Map.fold (fun _ -> Int.max) map hid_start in
  new_id, Ident.Map.add id new_id  map

let find_hid id map =
  try Ident.Map.find id map, map with
    Not_found -> add_hid_id id map

let pervasives name = "Stdlib." ^ name

let map = Array.make Namespace.size M.empty
let get namespace = map.(Namespace.id namespace)
let set namespace x = map.(Namespace.id namespace) <- x

(* Names used in recursive definitions are not considered when determining
   if a name is already attributed in the current environment.
   This is a complementary version of hidden_rec_items used by short-path. *)
let protected = ref S.empty

(* When dealing with functor arguments, identity becomes fuzzy because the same
   syntactic argument may be represented by different identifiers during the
   error processing, we are thus disabling disambiguation on the argument name
*)
let fuzzy = ref S.empty
let with_fuzzy id f =
  protect_refs [ R(fuzzy, S.add (Ident.name id) !fuzzy) ] f
let fuzzy_id namespace id = namespace = Module && S.mem (Ident.name id) !fuzzy

let with_hidden ids f =
  let update m id = S.add (Ident.name id.ident) m in
  protect_refs [ R(protected, List.fold_left update !protected ids)] f

let pervasives_name namespace name =
  match namespace, !enabled with
  | None, _ | _, true -> Out_name.create name
  | Some namespace, false ->
      match M.find name (get namespace) with
      | Associated_to_pervasives r -> r
      | Need_unique_name _ -> Out_name.create (pervasives name)
      | Uniquely_associated_to (id',r) ->
          let hid, map = add_hid_id id' Ident.Map.empty in
          Out_name.set r (human_unique hid id');
          Ident_conflicts.collect_explanation namespace hid id';
          set namespace @@ M.add name (Need_unique_name map) (get namespace);
          Out_name.create (pervasives name)
      | exception Not_found ->
          let r = Out_name.create name in
          set namespace
          @@ M.add name (Associated_to_pervasives r) (get namespace);
          r

(** Lookup for preexisting named item within the current {!printing_env} *)
let env_ident namespace name =
  if S.mem name !protected then None else
  match Namespace.lookup namespace name with
  | Pident id -> Some id
  | _ -> None
  | exception Not_found -> None

(** Associate a name to the identifier [id] within [namespace] *)
let ident_name_simple namespace id =
  match namespace, !enabled with
  | None, _ | _, false -> Out_name.create (Ident.name id)
  | Some namespace, true ->
    if fuzzy_id namespace id then Out_name.create (Ident.name id)
    else
      let name = Ident.name id in
      match M.find name (get namespace) with
      | Uniquely_associated_to (id',r) when Ident.same id id' ->
          r
      | Need_unique_name map ->
          let hid, m = find_hid id map in
          Ident_conflicts.collect_explanation namespace hid id;
          set namespace @@ M.add name (Need_unique_name m) (get namespace);
          Out_name.create (human_unique hid id)
      | Uniquely_associated_to (id',r) ->
          let hid', m = find_hid id' Ident.Map.empty in
          let hid, m = find_hid id m in
          Out_name.set r (human_unique hid' id');
          List.iter
            (fun (id,hid) ->
              Ident_conflicts.collect_explanation namespace hid id)
            [id, hid; id', hid' ];
          set namespace @@ M.add name (Need_unique_name m) (get namespace);
          Out_name.create (human_unique hid id)
      | Associated_to_pervasives r ->
          Out_name.set r ("Stdlib." ^ Out_name.print r);
          let hid, m = find_hid id Ident.Map.empty in
          set namespace @@ M.add name (Need_unique_name m) (get namespace);
          Out_name.create (human_unique hid id)
      | exception Not_found ->
          let r = Out_name.create name in
          set namespace
          @@ M.add name (Uniquely_associated_to (id,r) ) (get namespace);
          r

(** Same as {!ident_name_simple} but lookup to existing named identifiers
    in the current {!printing_env} *)
let ident_name namespace id =
  begin match env_ident namespace (Ident.name id) with
  | Some id' -> ignore (ident_name_simple namespace id')
  | None -> ()
  end;
  ident_name_simple namespace id

let reset () =
  Array.iteri ( fun i _ -> map.(i) <- M.empty ) map

let with_ctx f =
  let old = Array.copy map in
  try_finally f
    ~always:(fun () -> Array.blit old 0 map 0 (Array.length map))

end
let ident_name = Ident_names.ident_name
let reset_naming_context = Ident_names.reset

(* let ident ppf id = pp_print_string ppf
 *     (Out_name.print (Ident_names.ident_name_simple None id)) *)

(* let namespaced_ident namespace  id =
 *   Out_name.print (Ident_names.ident_name (Some namespace) id) *)

let instance_name global =
  (* Construct the stopgap syntax and then shove it in a string with the
     attribute after it. *)
  (* CR lmaurer: This is hacky and it loses the state of the [out_name]s that
     comprise the [out_ident]. Should presumably have a new constructor for
     [out_ident] instead? *)
  let rec string_of_global global =
    (* We can avoid calling [ident_name_simple] here because instance names are
       always global (which is bad - but the syntax is currently bad anyway) *)
    let ({ head; args } : Global_module.Name.t) = global in
    String.concat "" (head :: List.map string_of_arg args)
  and string_of_arg arg =
    let ({ param; value } : Global_module.Name.argument) = arg in
    Printf.sprintf "(%s)(%s)"
      (Global_module.Parameter_name.to_string param) (string_of_global value)
  in
  let printed_name =
    string_of_global global ^ " [@jane.non_erasable.instances]"
  in
  { printed_name }


(* Print a path *)

let ident_stdlib = Ident.create_persistent "Stdlib"

(* [non_shadowed_pervasive namespace path] checks whether [path] is [Stdlib.s]
   and can be printed as just [s] in [namespace]. *)
let non_shadowed_pervasive namespace = function
  | Pdot(Pident id, s) as path when Ident.same id ident_stdlib ->
      let namespace = Option.value namespace ~default:Type in
      begin match Namespace.lookup (Some namespace) s with
      | path' -> Path.same path path'
      | exception Not_found -> true
      end
  | _ -> false

let find_double_underscore s =
  let len = String.length s in
  let rec loop i =
    if i + 1 >= len then
      None
    else if s.[i] = '_' && s.[i + 1] = '_' then
      Some i
    else
      loop (i + 1)
  in
  loop 0

let rec module_path_is_an_alias_of env path ~alias_of =
  match Env.find_module path env with
  | { md_type = Mty_alias path'; _ } ->
    Path.same path' alias_of ||
    module_path_is_an_alias_of env path' ~alias_of
  | _ -> false
  | exception Not_found -> false

let expand_longident_head name =
  match find_double_underscore name with
  | None -> None
  | Some i ->
    Some
      (Ldot
        (Location.mknoloc (Lident (String.sub name 0 i)),
        (Location.mknoloc (Unit_info.modulize
            (String.sub name (i + 2) (String.length name - i - 2))))))

(* Simple heuristic to print Foo__bar.* as Foo.Bar.* when Foo.Bar is an alias
   for Foo__bar. This pattern is used by the stdlib. *)
let rec rewrite_double_underscore_paths_impl env p =
  match p with
  | Pdot (p, s) ->
    Pdot (rewrite_double_underscore_paths_impl env p, s)
  | Papply (a, b) ->
    Papply (rewrite_double_underscore_paths_impl env a,
            rewrite_double_underscore_paths_impl env b)
  | Pextra_ty (p, extra) ->
    Pextra_ty (rewrite_double_underscore_paths_impl env p, extra)
  | Pident id ->
    let name = Ident.name id in
    match expand_longident_head name with
    | None -> p
    | Some better_lid ->
      match Env.find_module_by_name_lazy better_lid env with
      | exception Not_found -> p
      | p', _ ->
          if module_path_is_an_alias_of env p' ~alias_of:p then
            p'
          else
          p

let rewrite_double_underscore_paths env p =
  if env == Env.empty then
    p
  else
    rewrite_double_underscore_paths_impl env p

let rec rewrite_double_underscore_longidents env (l : Longident.t) =
  match l with
  | Ldot (l, s) ->
      Ldot (Location.map (rewrite_double_underscore_longidents env) l, s)
  | Lapply (a, b) ->
      Lapply
        ( Location.map (rewrite_double_underscore_longidents env) a,
          Location.map (rewrite_double_underscore_longidents env) b )
  | Lident name ->
      begin
        match find_double_underscore name with
        | None -> l
        | Some i ->
            let l' =
              Ldot
                ( Location.mknoloc (Lident (String.sub name 0 i)),
                  Location.mknoloc
                    (Unit_info.modulize
                       (String.sub name (i + 2)
                          (String.length name - i - 2))) )
            in
            begin
              match
                (Env.find_module_by_name_lazy l env,
                 Env.find_module_by_name_lazy l' env)
              with
              | exception Not_found -> l
              | (p, _), (p', _) ->
                  if module_path_is_an_alias_of env p' ~alias_of:p then l'
                  else l
            end
      end

let rec tree_of_path namespace = function
  | Pident id ->
      Oide_ident (ident_name namespace id)
  | Pdot(_, s) as path when non_shadowed_pervasive namespace path ->
      Oide_ident (Ident_names.pervasives_name namespace s)
  | Pdot(p, s) ->
      Oide_dot (tree_of_path (Some Module) p, s)
  | Papply(p1, p2) ->
      Oide_apply (tree_of_path (Some Module) p1, tree_of_path (Some Module) p2)
  | Pextra_ty (p, extra) -> begin
      (* inline record types are syntactically prevented from escaping their
         binding scope, and are never shown to users. *)
      match extra with
        Pcstr_ty s ->
          Oide_dot (tree_of_path (Some Type) p, s)
      | Pext_ty ->
          tree_of_path None p
      | Punboxed_ty ->
          Oide_hash (tree_of_path namespace p)
    end

let tree_of_path namespace = function
  | Pident id when Ident.is_instance id ->
    (* Only when the instance name is the entire path (which is the only place
       a human could write it) is it worth printing the human-writable stopgap
       syntax for instance names *)
    Oide_ident (instance_name (Ident.to_global_exn id))
  | p -> tree_of_path namespace p

let tree_of_path namespace p =
  tree_of_path namespace (rewrite_double_underscore_paths !printing_env p)


(* Print a recursive annotation *)

let tree_of_rec = function
  | Trec_not -> Orec_not
  | Trec_first -> Orec_first
  | Trec_next -> Orec_next

(* Normalize paths *)

type param_subst = Id | Nth of int | Map of int list

let is_nth = function
    Nth _ -> true
  | _ -> false

let compose l1 = function
  | Id -> Map l1
  | Map l2 -> Map (List.map (List.nth l1) l2)
  | Nth n  -> Nth (List.nth l1 n)

let apply_subst s1 tyl =
  if tyl = [] then []
  (* cf. PR#7543: Typemod.type_package doesn't respect type constructor arity *)
  else
    match s1 with
      Nth n1 -> [List.nth tyl n1]
    | Map l1 -> List.map (List.nth tyl) l1
    | Id -> tyl

(* In the [Paths] constructor, more preferred paths are stored later in the
   list. *)

type best_path = Paths of Path.t list | Best of Path.t

(** Short-paths cache: the five mutable variables below implement a one-slot
    cache for short-paths
 *)
let printing_old = ref Env.empty
let printing_pers = ref Compilation_unit.Name.Set.empty
(** {!printing_old} and  {!printing_pers} are the keys of the one-slot cache *)

let printing_depth = ref 0
let printing_cont = ref ([] : Env.iter_cont list)
let printing_map = ref Path.Map.empty
(**
   - {!printing_map} is the main value stored in the cache.
   Note that it is evaluated lazily and its value is updated during printing.
   - {!printing_dep} is the current exploration depth of the environment,
   it is used to determine whenever the {!printing_map} should be evaluated
   further before completing a request.
   - {!printing_cont} is the list of continuations needed to evaluate
   the {!printing_map} one level further (see also {!Env.run_iter_cont})
*)

let rec index l x =
  match l with
    [] -> raise Not_found
  | a :: l -> if eq_type x a then 0 else 1 + index l x

let rec uniq = function
    [] -> true
  | a :: l -> not (List.memq (a : int) l) && uniq l

let rec normalize_type_path ?(cache=false) env p =
  try
    let (params, ty, _) = Env.find_type_expansion p env in
    match get_desc ty with
      Tconstr (p1, tyl, _) ->
        if List.length params = List.length tyl
        && List.for_all2 eq_type params tyl
        then normalize_type_path ~cache env p1
        else if cache || List.length params <= List.length tyl
             || not (uniq (List.map get_id tyl))
        then (Env.normalize_type_path None env p, Id)
        else
          let l1 = List.map (index params) tyl in
          let (p2, s2) = normalize_type_path ~cache env p1 in
          (p2, compose l1 s2)
    | _ ->
        (p, Nth (index params ty))
  with
    Not_found ->
      (Env.normalize_type_path None env p, Id)

let same_printing_env env =
  let used_pers = Env.used_persistent () in
  Env.same_types !printing_old env
  && Compilation_unit.Name.Set.equal !printing_pers used_pers

let set_printing_env env =
  printing_env := env;
  if !Clflags.real_paths ||
     !printing_env == Env.empty ||
     same_printing_env env then
    ()
  else begin
    (* printf "Reset printing_map@."; *)
    printing_old := env;
    printing_pers := Env.used_persistent ();
    printing_map := Path.Map.empty;
    printing_depth := 0;
    (* printf "Recompute printing_map.@."; *)
    let cont =
      Env.iter_types
        (fun p (p', _decl) ->
          let (p1, s1) = normalize_type_path env p' ~cache:true in
          (* Format.eprintf "%a -> %a = %a@." path p path p' path p1 *)
          if s1 = Id then
          try
            let r = Path.Map.find p1 !printing_map in
            match !r with
              Paths l -> r := Paths (p :: l)
            | Best p' -> r := Paths [p; p'] (* assert false *)
          with Not_found ->
            (* Jane Street: Often the best choice for printing [p1] is
               [p1] itself. And often [p1] is a path whose "penalty"
               would be reduced if the double-underscore rewrite
               applied.
            *)
            let rewritten_p1 = rewrite_double_underscore_paths env p1 in
            printing_map :=
              Path.Map.add p1 (ref (Paths [ p; rewritten_p1 ])) !printing_map)
        env in
    printing_cont := [cont];
  end

(* CR-soon zqian: Currently we immediately backtrack each mutation, which might
cause incoherent types/modes in a single printing. Instead, we should move
backtrack logic into [wrap_printing_env], which is called for each "printing
request". Unfortunately, that seems to interfere with type naming context. The
later is cleaned up in Ocaml 5.3, so we should retry once we merge 5.3. *)
let wrap_mutation f =
  let snap = Btype.snapshot () in
  try_finally f ~always:(fun () -> Btype.backtrack snap)

let wrap_printing_env ~reset_names env f =
  let old_env = !printing_env in
  set_printing_env env;
  if reset_names then reset_naming_context ();
  try_finally f ~always:(fun () -> set_printing_env old_env)

let wrap_printing_env ~error env f =
  if error then Env.without_cmis (wrap_printing_env ~reset_names:true env) f
  else wrap_printing_env ~reset_names:true env f

and wrap_printing_env_unguarded env f =
  wrap_printing_env ~reset_names:false env f

let rec lid_of_path = function
    Path.Pident id ->
      Longident.Lident (Ident.name id)
  | Path.Pdot (p1, s) | Path.Pextra_ty (p1, Pcstr_ty s)  ->
      Longident.Ldot (Location.mknoloc (lid_of_path p1), Location.mknoloc s)
  | Path.Papply (p1, p2) ->
      Longident.Lapply
        (Location.mknoloc (lid_of_path p1), Location.mknoloc (lid_of_path p2))
  | Path.Pextra_ty (p, Pext_ty) -> lid_of_path p
  | Path.Pextra_ty (p, Punboxed_ty) ->
    match p with
    | Pident id -> Longident.Lident (Ident.name id ^ "#")
    | Pdot (p, s) ->
      Longident.Ldot (Location.mknoloc (lid_of_path p),
                      Location.mknoloc(s ^ "#"))
    | Papply _ | Pextra_ty _ -> assert false

let is_unambiguous path env =
  let l = Env.find_shadowed_types path env in
  List.exists (Path.same path) l || (* concrete paths are ok *)
  match l with
    [] -> true
  | p :: rem ->
      (* allow also coherent paths:  *)
      let normalize p = fst (normalize_type_path ~cache:true env p) in
      let p' = normalize p in
      List.for_all (fun p -> Path.same (normalize p) p') rem ||
      (* also allow repeatedly defining and opening (for toplevel) *)
      let id = lid_of_path p in
      List.for_all (fun p -> Longident.same (lid_of_path p) id) rem &&
      Path.same p (fst (Env.find_type_by_name id env))

let penalty_size = 20

let name_penalty s =
  if s <> "" && s.[0] = '_' then
    penalty_size
  else
    match find_double_underscore s with
    | None -> 2
    | Some _ -> penalty_size

let ambiguity_penalty path env =
  if is_unambiguous path env then 0 else penalty_size

(* We add one to the cost of [nativeint_u], [int32_u], [int64_u], and
   [float32_u], as if they were hash-types (they used to be), so that
   user-defined aliases are preferred. *)
let unboxed_predef_penalty path =
  if List.exists (Path.same path)
       [ Predef.path_nativeint_u; Predef.path_int32_u;
         Predef.path_int64_u; Predef.path_float32_u ]
  then 1 else 0

let path_size path env =
  let rec size = function
      Pident id ->
        name_penalty (Ident.name id), -Ident.scope id
    | Pdot (p, id) | Pextra_ty (p, Pcstr_ty id) ->
        let (l, b) = size p in (name_penalty id + l, b)
    | Papply (p1, p2) ->
        let (l, b) = size p1 in
        (l + fst (size p2), b)
    | Pextra_ty (p, Pext_ty) ->
        size p
    | Pextra_ty (p, Punboxed_ty) ->
        let (l, b) = size p in (1 + l, b)
  in
  let l, s = size path in
  l + ambiguity_penalty path env + unboxed_predef_penalty path, s

let rec get_best_path r env =
  match !r with
    Best p' -> p'
  | Paths [] -> raise Not_found
  | Paths l ->
      r := Paths [];
      List.iter
        (fun p ->
          (* Format.eprintf "evaluating %a@." path p; *)
          match !r with
            Best p' when path_size p env >= path_size p' env -> ()
          | _ -> r := Best p)
        (List.rev l);
      get_best_path r env

let best_type_path p =
  if !printing_env == Env.empty
  then (p, Id)
  else if !Clflags.real_paths
  then (p, Id)
  else
    let (p', s) = normalize_type_path !printing_env p in
    let get_path () =
      try
        get_best_path (Path.Map.find p' !printing_map) !printing_env
      with Not_found -> rewrite_double_underscore_paths !printing_env p'
    in
    while !printing_cont <> [] &&
      fst (path_size (get_path ()) !printing_env) > !printing_depth
    do
      printing_cont := List.map snd (Env.run_iter_cont !printing_cont);
      incr printing_depth;
    done;
    let p'' = get_path () in
    (* Format.eprintf "%a = %a -> %a@." path p path p' path p''; *)
    (p'', s)

(* Print a type expression *)

let proxy ty = Transient_expr.repr (proxy ty)

(* When printing a type scheme, we print weak names.  When printing a plain
   type, we do not.  This type controls that behavior *)
type type_or_scheme = Type | Type_scheme

let is_non_gen mode ty =
  match mode with
  | Type_scheme -> is_Tvar ty && get_level ty <> generic_level
  | Type        -> false

let nameable_row row =
  row_name row <> None &&
  List.for_all
    (fun (_, f) ->
       match row_field_repr f with
       | Reither(c, l, _) ->
           row_closed row && if c then l = [] else List.length l = 1
       | _ -> true)
    (row_fields row)

(* This specialized version of [Btype.iter_type_expr] normalizes and
   short-circuits the traversal of the [type_expr], so that it covers only the
   subterms that would be printed by the type printer. *)
let printer_iter_type_expr f fm ty =
  match get_desc ty with
  | Tconstr(p, tyl, _) ->
      let (_p', s) = best_type_path p in
      List.iter f (apply_subst s tyl)
  | Tvariant row -> begin
      match row_name row with
      | Some(_p, tyl) when nameable_row row ->
          List.iter f tyl
      | _ ->
          iter_row f row
    end
  | Tobject (fi, nm) -> begin
      match !nm with
      | None ->
          let fields, _ = flatten_fields fi in
          List.iter
            (fun (_, kind, ty) ->
               if field_kind_repr kind = Fpublic then
                 f ty)
            fields
      | Some (_, l) ->
          List.iter f (List.tl l)
    end
  | Tfield(_, kind, ty1, ty2) ->
      if field_kind_repr kind = Fpublic then
        f ty1;
      f ty2
  | Tmod (ty, _) ->
      f ty
  | _ ->
      Btype.iter_type_expr f fm ty

type spine = TypeSet.t TransientTypeMap.t

type spine_pos = Full | Root of spine | Child of spine * TypeSet.t

let find_spine spine ty =
  TransientTypeMap.find_opt (Transient_expr.repr ty) spine

let enter_spine pos ty ty' =
  let step spine =
    let allowed =
      match find_spine spine ty with
      | Some _ as a -> a
      | None -> find_spine spine ty'
    in
    match allowed with
    | None -> Full
    | Some allowed -> Child (spine, allowed)
  in
  match pos with
  | Full -> Some Full
  | Root spine -> Some (step spine)
  | Child (spine, allowed) ->
      if TypeSet.mem ty allowed || TypeSet.mem ty' allowed then
        Some (step spine)
      else None

let step_skipped pos ty =
  match pos with
  | Child (spine, _) when Option.is_some (find_spine spine ty) -> Root spine
  | _ -> Full

let is_child_shown pos ty =
  match pos with
  | Full | Root _ -> true
  | Child (_, allowed) -> TypeSet.mem ty allowed

let printer_iter_shown_type_expr spine f fm ty =
  match spine with
  | Some table ->
      begin match find_spine table ty with
      | None -> printer_iter_type_expr (f None) fm ty
      | Some allowed ->
          let shown ty = TypeSet.mem ty allowed in
          let f ty = if shown ty then f spine ty in
          begin match get_desc ty with
          | Tarrow ((_, marg, mret), ty1, ty2, _) ->
              if shown ty1 then fm marg;
              if shown ty2 then fm mret;
              f ty1;
              f ty2
          | _ -> printer_iter_type_expr f fm ty
          end
      end
  | None -> printer_iter_type_expr (f None) fm ty

let has_matching_child parent is_target =
  let exception Found in
  try
    printer_iter_type_expr
      (fun c -> if is_target c then raise_notrace Found)
      (Fun.const ()) parent;
    begin match get_desc parent with
    | Tobject (fi, { contents = None }) ->
        is_target (snd (flatten_fields fi))
    | _ -> false
    end
  with Found -> true

let type_spine diffs =
  let open Errortrace in
  let allow allowed parent targets =
    if not (has_matching_child parent (fun c -> TypeSet.mem c targets))
    then allowed
    else
      TransientTypeMap.update (Transient_expr.repr parent)
        (fun cur ->
          let cur = Option.value cur ~default:TypeSet.empty in
          Some (TypeSet.union targets cur))
        allowed
  in
  let rec loop allowed = function
    | [] -> allowed
    | [{ got; expected }] ->
        List.fold_left (fun allowed ty ->
          TransientTypeMap.remove (Transient_expr.repr ty) allowed)
          allowed [got.ty; got.expanded; expected.ty; expected.expanded]
    | { got = g; expected = e } ::
      ({ got = g'; expected = e' } :: _ as rest) ->
        let step allowed d n =
          let targets = TypeSet.add n.ty (TypeSet.singleton n.expanded) in
          allow (allow allowed d.ty targets) d.expanded targets
        in
        loop (step (step allowed g g') e e') rest
  in
  let allowed = loop TransientTypeMap.empty diffs in
  if TransientTypeMap.is_empty allowed then None else Some allowed

let quoted_ident ppf x =
  Style.as_inline_code !Oprint.out_ident ppf x

(* Mode variables for mode polymorphism should only be printed if
  the following two flags are enabled *)
let mode_polymorphism_printing_enabled () =
  Language_extension.(
    is_at_least Mode_polymorphism Alpha
    && is_enabled Mode_polymorphism_printing)

let const_of_mode ~arg m =
  match With_locality.zap_to_legacy ~arg m with
  | Some _ as c -> c
  | None -> With_locality.Guts.check_const m

let is_mode_variable m =
  With_locality.check_generic m
  && Option.is_none (With_locality.Guts.check_const m)

let relevant_modes = ref []

let arrow_modes_of_types tys =
  let visited = ref TypeSet.empty in
  let modes = ref [] in
  let rec visit ty =
    if not (TypeSet.mem ty !visited) then begin
      visited := TypeSet.add ty !visited;
      begin match get_desc ty with
      | Tarrow ((_, marg, mret), _, _, _) ->
        modes := (mret, false) :: (marg, true) :: !modes
      | _ -> ()
      end;
      Btype.iter_type_expr visit (fun _ -> ()) ty
    end
  in
  List.iter visit tys;
  List.rev !modes

let zap_irrelevant_modes ~guarded modes =
  let bounds m =
    With_locality.Guts.get_floor m, With_locality.Guts.get_ceil m
  in
  let eq_bounds (floor1, ceil1) (floor2, ceil2) =
    With_locality.Const.equal floor1 floor2
    && With_locality.Const.equal ceil1 ceil2
  in
  let before = List.map bounds guarded in
  List.iter (fun (m, arg) ->
    if is_mode_variable m then begin
      let snap = Btype.snapshot () in
      ignore (With_locality.zap_to_legacy_force ~arg m);
      if not (List.equal eq_bounds before (List.map bounds guarded))
      then Btype.backtrack snap
    end)
    modes

let with_relevant_modes ~relevant ~got ~expected f =
  let snap = Btype.snapshot () in
  try_finally ~always:(fun () -> Btype.backtrack snap) (fun () ->
    let guarded =
      relevant @ List.map fst (arrow_modes_of_types expected)
    in
    zap_irrelevant_modes ~guarded (arrow_modes_of_types got);
    Misc.protect_refs [R (relevant_modes, relevant)] f)

module Internal_names : sig

  val reset : unit -> unit

  val add : Path.t -> unit

  val print_explanations : Env.t -> Fmt.formatter -> unit

end = struct

  let names = ref Ident.Set.empty

  let reset () =
    names := Ident.Set.empty

  let add p =
    match p with
    | Pident id ->
        let name = Ident.name id in
        if String.length name > 0 && name.[0] = '$' then begin
          names := Ident.Set.add id !names
        end
    | Pdot _ | Papply _ | Pextra_ty _ -> ()

  let print_explanations env ppf =
    let constrs =
      Ident.Set.fold
        (fun id acc ->
          let p = Pident id in
          match Env.find_type p env with
          | exception Not_found -> acc
          | decl ->
              match type_origin decl with
              | Existential constr ->
                  let prev = String.Map.find_opt constr acc in
                  let prev = Option.value ~default:[] prev in
                  String.Map.add constr (tree_of_path None p :: prev) acc
              | Definition | Rec_check_regularity -> acc)
        !names String.Map.empty
    in
    String.Map.iter
      (fun constr out_idents ->
        match out_idents with
        | [] -> ()
        | [out_ident] ->
            fprintf ppf
              "@ @[<2>@{<hint>Hint@}:@ %a@ is an existential type@ \
               bound by the constructor@ %a.@]"
              quoted_ident out_ident
              Style.inline_code constr
        | out_ident :: out_idents ->
            fprintf ppf
              "@ @[<2>@{<hint>Hint@}:@ %a@ and %a@ are existential types@ \
               bound by the constructor@ %a.@]"
              (Fmt.pp_print_list
                 ~pp_sep:(fun ppf () -> fprintf ppf ",@ ")
                 quoted_ident)
              (List.rev out_idents)
              quoted_ident out_ident
              Style.inline_code constr)
      constrs

end

(** Extends the curry accumulator with the argument mode [marg] of an
    arrow. *)
let curry_acc :
    ?instance:With_locality.lr ->
    Curry_mode.t ->
    With_locality.lr ->
    Curry_mode.t =
  fun ?instance acc marg ->
    match const_of_mode ~arg:true marg with
    | Some arg -> Curry_mode.add_const_arg acc arg
    | None ->
      if mode_polymorphism_printing_enabled ()
      then
        let marg = Option.value instance ~default:marg in
        Curry_mode.add_arg acc marg
          ~upper_areality:(With_locality.Guts.get_ceil marg).areality
      else
        Curry_mode.add_const_arg acc
          (With_locality.zap_to_legacy_force ~arg:true marg)

(** The view of a mode occurrence [m]; zaps [m] when it has to be a
    constant. *)
let curry_mode_of_occurrence :
    ?instance:With_locality.lr ->
    arg:bool ->
    With_locality.lr ->
    Curry_mode.t =
  fun ?instance ~arg m ->
    match const_of_mode ~arg m with
    | Some c -> Curry_mode.const c
    | None ->
      if mode_polymorphism_printing_enabled ()
      then
        let m = Option.value instance ~default:m in
        Variable
          { comonadic = With_locality.Comonadic.disallow_right m.comonadic;
            areality = Some (With_locality.Guts.get_ceil m).areality }
      else Curry_mode.const (With_locality.zap_to_legacy_force ~arg m)

(** Whether the return mode [m] of an arrow is the constant curry mode
    implied by [acc_mode]. Mutating: [m] is equated with the constant. *)
let equate_with_const_curry : With_locality.lr -> Curry_mode.t -> bool =
  fun m acc_mode ->
    match acc_mode with
    | Const { mode = c; _ } ->
      Result.is_ok (With_locality.equate m (With_locality.of_const c))
    | Variable _ -> false

let is_generic_curry_mode m =
  mode_polymorphism_printing_enabled () && is_mode_variable m

(** Forward reference to [Aliases.aliases_of], defined after [Variable_names].
    [Variable_names.reserve] needs the type aliases before the printer marks
    them. *)
let aliases_of_type : (?spine:spine -> type_expr -> transient_expr list) ref =
  ref (fun ?spine:_ _ -> assert false)

module Variable_names : sig
  val reset_names : unit -> unit

  val add_subst : (type_expr * type_expr) list -> unit

  val new_name : unit -> string
  val new_var_name : non_gen:bool -> type_expr -> unit -> string

  val name_of_type : (unit -> string) -> transient_expr -> string
  val name_of_modes : With_locality.lr -> string

  (** Whether the return mode [m] of an arrow can be elided: the arrow is
      then printed without parens and [m] is not printed. Mutates [m] when
      it must be zapped (see [equate_with_const_curry]). Must be called
      after [reserve], which decides the elisions. *)
  val is_implied_curry_mode : With_locality.lr -> Curry_mode.t -> bool
  val check_name_of_type : non_gen:bool -> transient_expr -> unit


  val reserve: ?spine:spine -> type_expr -> unit
  val reserve_with_base:
    ?spine:spine -> base:Curry_mode.t -> type_expr -> unit

  val remove_names : transient_expr list -> unit

  val with_local_names : (unit -> 'a) -> 'a

  (* Refresh the weak variable map in the toplevel; for [print_items], which is
     itself for the toplevel *)
  val refresh_weak : unit -> unit
end = struct
  type monadic_description =
    (With_locality.Monadic.Const.t, (allowed * allowed)) With_locality.Desc.t
  type comonadic_description =
    (With_locality.Comonadic.Const.t, (allowed * allowed)) With_locality.Desc.t
  type visible_pair =
    (monadic_description, comonadic_description) monadic_comonadic

  (* We map from types to names, but not directly; we also store a substitution,
     which maps from types to types.  The lookup process is
     "type -> apply substitution -> find name".  The substitution is presumed to
     be one-shot. *)
  let names = ref ([] : (transient_expr * string) list)
  let name_subst = ref ([] : (transient_expr * transient_expr) list)
  let name_counter = ref 0
  let named_vars = ref ([] : string list)
  let visited_key (px, full) (px', full') = px == px' && full = full'
  let visited_for_named_vars = ref ([] : (transient_expr * bool) list)

  module Desc = With_locality.Desc
  module C = With_locality.C

  (** Boxed var and morphisms (paths) to use in hashtables *)
  type boxedvar =
  | K : 'a C.obj * 'a Desc.Var.Head.t -> boxedvar
  type boxedpath =
  | P :
      { dst : 'b C.obj;
        var : 'a Desc.Var.Head.t;
        path : ('a, 'b, (allowed * disallowed)) C.morph
      }
      -> boxedpath

  (** The name of polymorphic mode variables will be
  determined by two variables and morphism pair. The object
  types are irrelevant, and are thus forgotten. See the
  [name] field of [simple_edge] for more explanation *)
  type ('a,'b) morphl = ('a, 'b, (allowed * disallowed)) C.morph
  type monadic_morph =
    (With_locality.Monadic.Const.t, With_locality.Monadic.Const.t) morphl
  type comonadic_morph =
    (With_locality.Comonadic.Const.t, With_locality.Comonadic.Const.t)
      morphl
  type closing_over_morph =
    (With_locality.Monadic.Const.t, With_locality.Comonadic.Const.t) morphl

  type boxedname =
  | Simple_name :
      { target : 'c Desc.Var.Head.t;
        src : 'd Desc.Var.Head.t;
        via : (monadic_morph, comonadic_morph) monadic_comonadic
      }
      -> boxedname
  | Comonadic_name :
      { target : 'c Desc.Var.Head.t;
        src : 'd Desc.Var.Head.t;
        morph : comonadic_morph
      }
      -> boxedname

  module VarTbl = Hashtbl.Make (struct
    type t = boxedvar
    let equal (K (_, v1)) (K (_, v2)) = Desc.Var.Head.equal v1 v2
    let hash (K (_, v)) = Desc.Var.Head.hash v
  end)

  module VarPairMap = Std_map.Make (struct
    type t = boxedvar * boxedvar
    let compare (K (_, v1), K (_, v1')) (K (_, v2), K (_, v2')) =
      match Int.compare v1.desc_id v2.desc_id with
      | 0 -> Int.compare v1'.desc_id v2'.desc_id
      | c -> c
  end)

  module Paths = struct
    module Store (X : sig
      type s
      type d
      val dst : d C.obj
    end) =
    struct
      module Morph_set = Std_set.Make (struct
        type t = (X.s, X.d) morphl
        let compare m1 m2 = C.compare_morph X.dst m1 m2
      end)

      type t = Morph_set.t VarPairMap.t

      let empty : t = VarPairMap.empty

      let add key path t =
        let set =
          match VarPairMap.find_opt key t with
          | None -> Morph_set.singleton path
          | Some set -> Morph_set.add path set
        in
        VarPairMap.add key set t

      let find key t =
        match VarPairMap.find_opt key t with
        | None -> []
        | Some set -> Morph_set.elements set
    end

    module Monadic_paths = Store (struct
      type s = With_locality.Monadic.Const.t
      type d = With_locality.Monadic.Const.t
      let dst = With_locality.obj_monadic
    end)

    module Comonadic_paths = Store (struct
      type s = With_locality.Comonadic.Const.t
      type d = With_locality.Comonadic.Const.t
      let dst = With_locality.obj_comonadic
    end)

    module Closing_over_paths = Store (struct
      type s = With_locality.Monadic.Const.t
      type d = With_locality.Comonadic.Const.t
      let dst = With_locality.obj_comonadic
    end)

    type ('s, 'd) table =
      | Monadic :
          (With_locality.Monadic.Const.t,
           With_locality.Monadic.Const.t) table
          (** Tracks all paths from a visible monadic mode
          variable to another.

          A path from one mode variable to another is defined as follows:
          let [(v, f)] and [(u, h)] be two visible morphvars,
          such that [v] can reach [u] by following vlowers.
          Let [g] be one such composition of vlower functions. By
          transitivity, we know the following to be true: [g u <= v].

          A path from [(v, f)] to [(u, h)] is defined as: [f ∘ g ∘ h'],
          where [h'] is the left adjoint of [h] *)
      | Comonadic :
          (With_locality.Comonadic.Const.t,
           With_locality.Comonadic.Const.t) table
          (** Tracks all paths from a visible comonadic mode
          variable to another. See description of
          [Monadic] for a definition of a path *)
      | Closing_over :
          (With_locality.Monadic.Const.t,
           With_locality.Comonadic.Const.t) table
          (** Tracks all paths from a visible comonadic mode
          variable to visible monadic mode variable. Since
          the path goes from a comonadic to a monadic mode,
          it will have to go through a "monadic to comonadic"
          morphism. These paths will correspond to a closing
          over relation between two mode variables

          See description of [Monadic] for a definition of
          a path *)

    type t =
      { mutable monadic : Monadic_paths.t;
        mutable comonadic : Comonadic_paths.t;
        mutable closing_over : Closing_over_paths.t
      }

    let create () =
      { monadic = Monadic_paths.empty;
        comonadic = Comonadic_paths.empty;
        closing_over = Closing_over_paths.empty
      }

    let reset t =
      t.monadic <- Monadic_paths.empty;
      t.comonadic <- Comonadic_paths.empty;
      t.closing_over <- Closing_over_paths.empty

    let src_obj : type s d. (s, d) table -> s C.obj =
      function
      | Monadic -> With_locality.obj_monadic
      | Comonadic -> With_locality.obj_comonadic
      | Closing_over -> With_locality.obj_monadic

    let dst_obj : type s d. (s, d) table -> d C.obj =
      function
      | Monadic -> With_locality.obj_monadic
      | Comonadic -> With_locality.obj_comonadic
      | Closing_over -> With_locality.obj_comonadic

    let add : type s d.
        t -> (s, d) table -> boxedvar * boxedvar -> (s, d) morphl -> unit =
      fun t table key path ->
      match table with
      | Monadic -> t.monadic <- Monadic_paths.add key path t.monadic
      | Comonadic -> t.comonadic <- Comonadic_paths.add key path t.comonadic
      | Closing_over ->
        t.closing_over <- Closing_over_paths.add key path t.closing_over

    let find : type s d.
        t -> (s, d) table -> boxedvar * boxedvar -> ((s, d) morphl) list =
      fun t table key ->
      match table with
      | Monadic -> Monadic_paths.find key t.monadic
      | Comonadic -> Comonadic_paths.find key t.comonadic
      | Closing_over -> Closing_over_paths.find key t.closing_over
  end

  (** Tracks the mapping of monadic and comonadic mode
  descriptions visible in the type *)
  let visible_pairs = ref ([] : visible_pair list)

  (* [printed_aliases] is a subset of [aliased_pairs] that records aliased mode
  pairs that have already been printed, along with the name of their alias *)
  let aliased_pairs = ref ([] : visible_pair list)
  let printed_aliases = ref ([] : (visible_pair * string) list)

  (** Tracks all mode variables that may occur in the above
  list (for fast visibility checking) *)
  let visible_vars = VarTbl.create 17

  let visible_paths = Paths.create ()

  (** counter used to generate names for polymorphic mode variables *)
  let modename_counter = ref 0
  let modenames = ref ([] : (boxedname * string) list)

  let weak_counter = ref 1
  let weak_var_map = ref TypeMap.empty
  let named_weak_vars = ref String.Set.empty

  let add_named_var tty =
    match tty.desc with
      Tvar { name = Some name } | Tunivar { name = Some name } ->
        if List.mem name !named_vars then () else
        named_vars := name :: !named_vars
    | _ -> ()

  let rec add_named_vars spine ty =
    let tty = Transient_expr.repr ty in
    let px = proxy ty in
    let full =
      Option.is_none (Option.bind spine (fun s -> find_spine s ty))
    in
    let key = px, full in
    if not (List.exists (visited_key key) !visited_for_named_vars) then begin
      visited_for_named_vars := key :: !visited_for_named_vars;
      match tty.desc with
      | Tvar _ | Tunivar _ ->
          add_named_var tty
      | _ ->
          printer_iter_shown_type_expr spine add_named_vars (Fun.const ()) ty
    end

  let eq_pair :
      visible_pair
      -> visible_pair
      -> bool =
    fun { monadic = mon0; comonadic = com0 }
        { monadic = mon1; comonadic = com1 } ->
    Desc.equal With_locality.obj_monadic mon0 mon1
    && Desc.equal With_locality.obj_comonadic com0 com1

  let mem_pair pair pairs = List.exists (eq_pair pair) pairs

  (* The following preprocessing step registers all the
    modes pointed to by a type. Recall that a [With_locality.lr]
    has two parts: { monadic; comonadic }. We need to
    register each individual mode variable, as well as
    the association between the monadic and comonadic
    parts.

    The former are registered in a VarTbl, the latter
    in a list of mode descriptions
  *)
  let add_visible : type a. a C.obj -> (a, (allowed * allowed)) Desc.t -> unit =
    fun dst desc ->
      match desc with
      | Amode _ -> ()
      | Amodevar (Amorphvar (v, f)) ->
        let src = C.src dst f in
        let v = K (src, v) in
        VarTbl.add visible_vars v ()

  let pair_of_mode ({ monadic; comonadic } : With_locality.lr) =
    let monadic = With_locality.get_monadic_desc monadic in
    let comonadic = With_locality.get_comonadic_desc comonadic in
    { monadic; comonadic }

  let is_aliased pair = List.exists (eq_pair pair) !aliased_pairs

  let mark_aliased pair =
    if not (is_aliased pair) then aliased_pairs := pair :: !aliased_pairs

  (** Aliased types of the type being reserved, see [aliases_of_type] *)
  let type_aliases = ref ([] : transient_expr list)

  let is_type_alias ty = List.memq (proxy ty) !type_aliases

  (** [should_walk ~walked_type_aliases ty] returns [false] iff [ty] is a type
      alias whose body was already walked, since the printer prints later
      occurrences as the alias name. Otherwise, it returns [true] and records
      [ty] in [walked_type_aliases] if it is a type alias. *)
  let should_walk ~walked_type_aliases ty =
    let px = proxy ty in
    if not (List.memq px !type_aliases) then true
    else if List.memq px !walked_type_aliases then false
    else begin
      walked_type_aliases := px :: !walked_type_aliases;
      true
    end

  (** [register_visible_modes] iterates over the type and registers every
      visible mode variable. *)
  let register_visible_modes spine ty =
    let seen = ref [] in
    let walked_type_aliases = ref [] in
    let register_visible_mode (mode : With_locality.lr) =
      if is_mode_variable mode then begin
        let ({ monadic; comonadic } as pair) = pair_of_mode mode in
        add_visible With_locality.obj_monadic monadic;
        add_visible With_locality.obj_comonadic comonadic;
        if mem_pair pair !seen then mark_aliased pair
        else seen := pair :: !seen;
        if not (mem_pair pair !visible_pairs) then
          visible_pairs := pair :: !visible_pairs
      end
    in
    let rec visit spine ty =
      if should_walk ~walked_type_aliases ty then
        printer_iter_shown_type_expr spine visit register_visible_mode ty
    in
    visit spine ty

  (* The next preprocessing step registers all direct
    paths from one visible mode variable to another.
  *)

  type stack = unit VarTbl.t

  (* Find the [b -> Paths.src_obj table] morphism
    associated with some visible variable [v] of object
    type [b] *)
  let find_visible_morph_opt : type b s d.
      (s, d) Paths.table -> b C.obj -> b Desc.Var.Head.t
      -> ((b, s, (allowed * allowed)) C.morph) option =
    fun table obj v ->
      let sobj = Paths.src_obj table in
      let desc_of_pair (pair : visible_pair)
          : (s, (allowed * allowed)) Desc.t =
        match table with
        | Paths.Monadic -> pair.monadic
        | Paths.Comonadic -> pair.comonadic
        | Paths.Closing_over -> pair.monadic
      in
      let find_match pair =
        match desc_of_pair pair with
        | Desc.Amodevar (Amorphvar (u, f)) ->
            if not (Desc.Var.Head.equal v u) then None else begin
              let obj' = C.src sobj f in
                match C.equal_obj obj obj' with
                | Is_eq ->
                  let (f : ((b, s, (allowed * allowed)) C.morph)) = f in
                  Some f
                | Is_not_eq ->
                  fatal_error "Out_type.find_visible_morph_opt"
            end
        | Desc.Amode _ -> None
      in
      List.find_map find_match !visible_pairs

  let visible : type b. b C.obj -> b Desc.Var.Head.t -> bool =
    fun obj v ->
      VarTbl.mem visible_vars (K (obj, v))

  (** Find all direct paths (via vlowers) from some
    variable [v] to all other reachable visible variables
    at generic level. Each path has an associated morphism.

    [stack] holds the variables on the current search path,
    so as to prevent cycles. Variables are removed on exit,
    so that each acyclic path reaching a variable is registered.

   WARNING: cycles are *not* registered
      as a separate morphism:
      e.g.: let [w] be a visible generic variable with
            the following (vlower) edges:
            v -f> u1 -g> u2 -g'> u1 -h> w
            [find_paths v] will return only the direct
            path [(f ∘ h)]
      In the future, we might want to register all
      paths. This will require a lattice of morphisms,
      so we can calculate the fixed point of cycle *)
  let rec paths_to_visible :
      type b. stack:stack
      -> b C.obj -> b Desc.Var.Head.t
      -> boxedpath list =
    fun ~stack dst v ->
      if visible dst v then [P { dst; var = v; path = C.id }]
      else paths_from_vlowers ~stack dst v

  and paths_from_vlowers :
      type b. stack:stack
      -> b C.obj -> b Desc.Var.Head.t
      -> boxedpath list =
    fun ~stack dst v ->
      if VarTbl.mem stack (K (dst, v)) then [] else begin
        VarTbl.add stack (K (dst, v)) ();
        let paths =
          List.concat_map (fun (Desc.Var.Amorphvar (w, f)) ->
            let fsrc = C.src dst f in
            let w = Desc.Var.force fsrc w in
            if w.desc_level <> generic_level then []
            else
              List.map (fun (P { dst = gdst; var = u; path = g }) ->
                match C.equal_obj fsrc gdst with
                | Is_eq -> P { dst; var = u; path = C.compose dst f g }
                | Is_not_eq -> fatal_error "Out_type.paths_from_vlowers")
                (paths_to_visible ~stack fsrc w))
            v.desc_vlower
        in
        VarTbl.remove stack (K (dst, v));
        paths
      end

  let find_paths : boxedvar -> boxedpath list =
    fun (K (dst, v)) ->
      paths_from_vlowers ~stack:(VarTbl.create 17) dst v

  (** [find_path_from_description] constructs all morphisms
    from one visible mode variable to another, and records
    them in the [table] of [visible_paths].
    [find_visible_morph_opt table] takes a variable as
    input, and returns its associated morphism.
    See [Paths.Monadic] for an explanation of how this morphism is
    constructed. *)
  let find_path_from_description :
      type s d.
      (d, (allowed * allowed)) Desc.t
      -> (s, d) Paths.table
      -> unit =
    fun desc table ->
      let dst = Paths.dst_obj table in
      let bobj = Paths.src_obj table in
      match desc with
      | Amode _ -> ()
      | Amodevar (Amorphvar (v, f)) ->
        let fsrc = C.src dst f in
        let v = K (fsrc, v) in
        let paths = find_paths v in
        List.iter (fun (P { dst = gdst; var = u; path = g }) ->
          match C.equal_obj fsrc gdst with
            | Is_eq ->
              let gsrc = C.src gdst g in
              Option.iter (fun h ->
                let h' = C.left_adjoint bobj h in
                let fg = C.compose dst (C.disallow_right f) g in
                let fgh' = C.compose dst fg h' in
                Paths.add visible_paths table (v, (K (gsrc, u))) fgh'
              ) (find_visible_morph_opt table gsrc u)
            | Is_not_eq ->
              fatal_error "Out_type.find_path_from_description"
          ) paths

  (** [add_visible_paths] is expensive and should be called once during
      preprocessing. It finds all paths between visible variables. Recall that
      each visible mode in a signature is a pair of variables: a monadic
      variable and a comonadic variable. [add_visible_paths] finds the paths
      from monadic variables to monadic variables, the paths from comonadic
      variables to comonadic variables, and finally the paths from comonadic
      variables to monadic variables. *)
  let add_visible_paths () =
    List.iter
      (fun { monadic; comonadic } ->
        find_path_from_description monadic Paths.Monadic;
        find_path_from_description comonadic Paths.Comonadic;
        find_path_from_description comonadic Paths.Closing_over
      ) !visible_pairs

  type simple_edge =
    { via :
        (monadic_morph, comonadic_morph)
          monadic_comonadic;
        (** The pair of morphisms between the two modes.
        The monadic morphism gives a path from the
        monadic part of [src] to the monadic part of
        [target], the comonadic morphism gives a path
        from the comonadic part of [target] to the
        comonadic part of [src] *)
      name : boxedname;
        (** When printing, we name edges rather than
        nodes, such that we can print monadic and
        comonadic constraints in different bounds, thus
        only printing left_only morphisms. A name is
        identified by its two endpoint variables and
        the morphisms in [via], so edges with the same
        endpoints and morphisms share a printed name.
        The endpoints are the comonadic variables of
        the two modes when both are variables, and
        their monadic variables otherwise. *)
    }

  type comonadic_edge =
    { c_via : comonadic_morph;
        (** The comonadic morphism between two modes
        when there is no path between their monadic
        counterparts. This edge represents a partial
        constraint between two modes. The morphism
        gives a path from [target] to [src] *)
      c_name : boxedname;
        (** The boxed name of [c_via] *)
    }

  (** [closing_over_edge] describes a specific pattern
  that may arise between an argument, a return and a
  curry-mode.

  Consider the following function (the K-combinator)
  let k x y = x

  The mode of the argument [x] describes a lower bound on
  the inner return. But when [k] is partially applied, this
  mode also describes an upper bound on the closure [k x].

  We want to print such a pattern as follows:

  [k : x @ [< 'm] -> (y @ 'n -> x @ [> 'm]) @ [> close('m)]]

  Where [close('m)] denotes a relation to the comonadic
  parts of the argument, and the monadic part of the return *)

  (** A [closing_over_edge] describes a relationship between
  three visible mode variables: [src], [target] and [curry] *)
  type closing_over_edge =
    { cls_target : closing_over_morph;
        (** A path from [curry] to monadic
        part of [target] *)
      cls_src : comonadic_morph;
        (** A path from [curry] to comonadic
        part of [src] *)
      cls_edge : simple_edge
        (** the edge from [src] to [target].
        The name of a [closing_over_edge]
        corresponds to the name of [cls_edge]. *)
    }

  type edge_as_lower =
  | Lower_simple of simple_edge
      (** a lower bound constraint between two alloc modes *)
  | Lower_comonadic of comonadic_edge
      (** a lower bound constraint between the comonadic parts
      of two alloc modes *)
  | Lower_closing_over_to of closing_over_edge
      (** a lower bound constraint between the monadic part
      of one mode and the comonadic part of another *)

  type edge_as_upper =
  | Upper_simple of simple_edge
      (** an upper bound constraint between two alloc modes *)
  | Upper_comonadic of comonadic_edge
      (** an upper bound constraint between the comonadic parts *)

   let dupper_lr : type a. a C.obj -> (a, (allowed * allowed)) Desc.t -> a =
    fun dst descr ->
      match descr with
      | Amode l -> l
      | Amodevar (Amorphvar (v, f)) ->
        C.apply dst f v.desc_upper

  let dlower_lr : type a. a C.obj -> (a, (allowed * allowed)) Desc.t -> a =
    fun dst descr ->
      match descr with
      | Amode l -> l
      | Amodevar (Amorphvar (v, f)) ->
        C.apply dst f v.desc_lower

  (** [construct_morphs] returns a list of morphisms from [src_descr] to
      [target_descr], where each morphism [f] in the list satisfies
      [f target_descr <= src_descr]. *)
  let construct_morphs :
      type a. (a, a) Paths.table
        -> (a, (allowed * allowed)) Desc.t
        -> (a, (allowed * allowed)) Desc.t
        -> ((a, a) morphl) list =
    fun table src_descr target_descr ->
      let dst = Paths.dst_obj table in
      match src_descr, target_descr with
      | Amodevar (Amorphvar (v, f)), Amodevar (Amorphvar (u, g)) ->
        let vobj = C.src dst f in
        let uobj = C.src dst g in
        let src_lower = C.apply dst f v.desc_lower in
        let target_upper = C.apply dst g u.desc_upper in
        if C.le dst target_upper src_lower
        then [C.id] (* [target <= src] already holds by bounds *)
        else Paths.find visible_paths table (K (vobj, v), K (uobj, u))
      | _, _ ->
        let src_lower = dlower_lr dst src_descr in
        let target_upper = dupper_lr dst target_descr in
        if C.le dst target_upper src_lower
        then [C.id] (* [target <= src] already holds by bounds *)
        else [With_locality.meet_const_morph src_lower]

  let construct_closing_over_morphs :
      (With_locality.Comonadic.Const.t, allowed * allowed) Desc.t
      -> (With_locality.Monadic.Const.t, allowed * allowed) Desc.t
      -> closing_over_morph list =
    fun src_descr target_descr ->
    match src_descr, target_descr with
    | Amodevar (Amorphvar (v, f)), Amodevar (Amorphvar (u, g)) ->
      let vobj = C.src With_locality.obj_comonadic f in
      let uobj = C.src With_locality.obj_monadic g in
        Paths.find visible_paths Paths.Closing_over (K (vobj, v), K (uobj, u))
    | _, _ -> []

  let construct_monadic_morphs src_descr target_descr =
    construct_morphs Paths.Monadic src_descr target_descr

  let construct_comonadic_morphs src_descr target_descr =
    construct_morphs Paths.Comonadic src_descr target_descr

  (* Tests whether the relation between two descriptions cannot be decided by
  their bounds. A constraint decided by bounds does not need to be printed *)
  let order_is_not_decided_by_bounds :
      type a. a C.obj
      -> (a, (allowed * allowed)) Desc.t
      -> (a, (allowed * allowed)) Desc.t
      -> bool =
    fun dst a0 a1 ->
      let upper0 = dupper_lr dst a0 in
      let lower0 = dlower_lr dst a0 in
      let upper1 = dupper_lr dst a1 in
      let lower1 = dlower_lr dst a1 in
      not (C.le dst upper0 lower1 || C.le dst upper1 lower0)

  let descr_is_var : type a. (a, (allowed * allowed)) Desc.t -> bool =
    fun v ->
      match v with
      | Amode _ -> false
      | Amodevar _ -> true

  (** We only want to print a constraint (and thus
  construct an edge) between [(mon0, com0)] and
  [(mon1, com1)] whenever the following conditions
  are all true:

  1) Either [compare mon0 mon1], or
     [compare com0 com1] can't be decided via bounds
  2) Either [mon0] and [mon1] are both variables,
     or [com0] and [com1] are both variables
  3) [(mon0, com0)] and [(mon1, com1)] are not equal
  *)
  let construct_edge_condition :
      visible_pair
      -> visible_pair
      -> bool =
    fun ({ monadic = mon0; comonadic = com0 } as pair0)
        ({ monadic = mon1; comonadic = com1 } as pair1) ->
      let order_is_not_decided =
        order_is_not_decided_by_bounds With_locality.obj_monadic mon0 mon1
        || order_is_not_decided_by_bounds
             With_locality.obj_comonadic com0 com1
      in
      let check_signature =
        (descr_is_var mon0 && descr_is_var mon1)
        || (descr_is_var com0 && descr_is_var com1)
      in
      let pairs_ne = not (eq_pair pair0 pair1) in
      order_is_not_decided && check_signature && pairs_ne

  let construct_name :
      visible_pair
      -> (monadic_morph, comonadic_morph) monadic_comonadic
      -> visible_pair
      -> boxedname =
    fun { monadic = mon0; comonadic = com0 }
        via
        { monadic = mon1; comonadic = com1 } ->
      match com0, com1 with
      | Amodevar (Amorphvar (v, _)), Amodevar (Amorphvar (u, _)) ->
        Simple_name { target = u; src = v; via }
      | _, _ ->
        match mon0, mon1 with
        | Amodevar (Amorphvar (v, _)), Amodevar (Amorphvar (u, _)) ->
          Simple_name { target = u; src = v; via }
        | _, _ ->
          fatal_error
            "Out_type.construct_name: edge without variable endpoints"

  let construct_comonadic_name :
      visible_pair
      -> comonadic_morph
      -> visible_pair
      -> boxedname =
    fun { comonadic = com0 }
        com_morph
        { comonadic = com1 } ->
      match com0, com1 with
      | Amodevar (Amorphvar (v, _)), Amodevar (Amorphvar (u, _)) ->
        Comonadic_name { target = u; src = v; morph = com_morph }
      | _, _ ->
        fatal_error
          "Out_type.construct_comonadic_name: edge without variable endpoints"

  let construct_simple_between pair0 pair1 =
    let mon_morphs =
      construct_monadic_morphs pair0.monadic pair1.monadic
    in
    let com_morphs =
      construct_comonadic_morphs pair1.comonadic pair0.comonadic
    in
    List.concat_map (fun com_morph ->
      List.map (fun mon_morph ->
        let via = { monadic = mon_morph; comonadic = com_morph } in
        { via; name = construct_name pair0 via pair1 })
        mon_morphs)
      com_morphs

  let check_closing_over_candidate pair0 pair1 =
    List.exists
      (fun pair2 ->
        let closing_over_morphs =
          construct_closing_over_morphs pair1.comonadic pair2.monadic
        in
        let edges =
          if construct_edge_condition pair0 pair2
          then construct_simple_between pair0 pair2
          else []
        in
        not (List.is_empty edges)
        && not (List.is_empty closing_over_morphs))
      !visible_pairs

  let construct_comonadic_between pair0 pair1 =
    let mon_morphs =
      construct_monadic_morphs pair0.monadic pair1.monadic
    in
    let com_morphs =
      construct_comonadic_morphs pair1.comonadic pair0.comonadic
    in
    if List.is_empty mon_morphs
       && order_is_not_decided_by_bounds With_locality.obj_comonadic
            pair0.comonadic pair1.comonadic
       && not (check_closing_over_candidate pair0 pair1)
    then
      List.map (fun com_morph ->
        let c_name = construct_comonadic_name pair0 com_morph pair1 in
        { c_via = com_morph; c_name })
        com_morphs
    else []

  let eq_morph : type a0 a1 b l0 r0 l1 r1.
      b C.obj
      -> (a0, b, l0 * r0) C.morph
      -> (a1, b, l1 * r1) C.morph
      -> bool =
    fun obj f g ->
    match C.equal_morph obj f g with
    | Is_eq -> true
    | Is_not_eq -> false

  let eq_boxedname n1 n2 =
    match n1, n2 with
    | Simple_name { target = v; src = v'; via = via1 },
      Simple_name { target = u; src = u'; via = via2 } ->
      Desc.Var.Head.equal v u
      && Desc.Var.Head.equal v' u'
      && eq_morph With_locality.obj_monadic via1.monadic via2.monadic
      && eq_morph With_locality.obj_comonadic via1.comonadic via2.comonadic
    | Comonadic_name { target = v; src = v'; morph = f },
      Comonadic_name { target = u; src = u'; morph = g } ->
      Desc.Var.Head.equal v u
      && Desc.Var.Head.equal v' u'
      && eq_morph With_locality.obj_comonadic f g
    | Simple_name _, Comonadic_name _ | Comonadic_name _, Simple_name _ ->
      false

  let closing_over_composition { cls_target; cls_src; _ } =
    C.compose With_locality.obj_comonadic cls_src cls_target

  let eq_closing_over e1 e2 =
    eq_boxedname e1.cls_edge.name e2.cls_edge.name
    && C.compare_morph With_locality.obj_comonadic
         (closing_over_composition e1)
         (closing_over_composition e2)
       = 0

  let dedup_closing_over edges =
    List.rev
      (List.fold_left
         (fun acc e ->
           if List.exists (eq_closing_over e) acc then acc else e :: acc)
         [] edges)

  let construct_closing_over_to pair1 =
    let edges =
    List.concat_map (fun pair0 ->
      let com_morphs =
        construct_comonadic_morphs pair1.comonadic pair0.comonadic
      in
      List.concat_map (fun pair2 ->
        let closing_over_morphs =
          construct_closing_over_morphs pair1.comonadic pair2.monadic
        in
        let simple_edges =
          if construct_edge_condition pair0 pair2
          then construct_simple_between pair0 pair2
          else []
        in
        List.concat_map (fun edge ->
          List.concat_map (fun cls_morph ->
            List.map (fun com_morph ->
                { cls_target = cls_morph;
                  cls_src = com_morph;
                  cls_edge = edge
                })
              com_morphs)
            closing_over_morphs)
          simple_edges)
        !visible_pairs)
      !visible_pairs
    in
    List.map (fun e -> Lower_closing_over_to e) (dedup_closing_over edges)

  let construct_edges_between pair0 pair1 =
    if not (construct_edge_condition pair0 pair1) then [], []
    else
      let simple = construct_simple_between pair0 pair1 in
      let comonadic = construct_comonadic_between pair0 pair1 in
      simple, comonadic

  let construct_edges_to :
      visible_pair -> edge_as_lower list =
    fun pair1 ->
      let edges =
        List.concat_map (fun pair0 ->
          let simple, comonadic = construct_edges_between pair0 pair1 in
          List.map (fun e -> Lower_simple e) simple
          @ List.map (fun e -> Lower_comonadic e) comonadic)
          !visible_pairs
      in
      (* closing over edges are special, and only ever get printed on the lower
      bound of a curry mode: it is therefore sufficient to find them as part of
      [construct_edges_to]. *)
      construct_closing_over_to pair1 @ edges

  let construct_edges_from :
      visible_pair -> edge_as_upper list =
    fun pair0 ->
      List.concat_map (fun pair1 ->
        let simple, comonadic = construct_edges_between pair0 pair1 in
        List.map (fun e -> Upper_simple e) simple
        @ List.map (fun e -> Upper_comonadic e) comonadic)
        !visible_pairs

  let name_is_already_used name =
    List.mem name !named_vars
    || List.exists (fun (_, name') -> name = name') !names
    || String.Set.mem name !named_weak_vars
    || List.exists (fun (_, name') -> name = name') !modenames
    || List.exists (fun (_, name') -> name = name') !printed_aliases

  let pick_name : int -> string = fun i ->
    match i with
    | 0 -> "m"
    | 1 -> "n"
    | 2 -> "o"
    | 3 -> "p"
    | 4 -> "q"
    | _ -> Fmt.asprintf "mm%d" (i - 5)

  let rec new_mode_name () =
    let cnt = !modename_counter in
    modename_counter := cnt + 1;
    let m = pick_name cnt in
    if name_is_already_used m then new_mode_name () else m

  let add_named_modevar name =
    let mopt =
      List.find_opt
        (fun (name', _) -> eq_boxedname name name')
        !modenames
    in
    match mopt with
    | Some (_, m) -> "'" ^ m
    | None ->
      let m = new_mode_name () in
      modenames := (name, m) :: !modenames;
      "'" ^ m

  type 'a interval = { lo: 'a; hi: 'a }
  let construct_raw_bounds { monadic; comonadic } :
      string interval =
    let mupper = dupper_lr With_locality.obj_monadic monadic in
    let mlower = dlower_lr With_locality.obj_monadic monadic in
    let cupper = dupper_lr With_locality.obj_comonadic comonadic in
    let clower = dlower_lr With_locality.obj_comonadic comonadic in
    let lower =
      With_locality.Const.merge
        { monadic = mupper; comonadic = clower }
    in
    let upper =
      With_locality.Const.merge
        { monadic = mlower; comonadic = cupper }
    in
    let lower = With_locality.Const.diff lower With_locality.Const.min in
    let upper = With_locality.Const.diff upper With_locality.Const.max in
    { lo = Fmt.asprintf "%a"
             With_locality.Const.Option.partial_print lower;
      hi = Fmt.asprintf "%a"
             With_locality.Const.Option.partial_print upper}

  let print_raw_upper_bound ppf edge =
    match edge with
    | Upper_simple { via; name } ->
      let m = add_named_modevar name in
      With_locality.pretty_print_monadic_morph
        (fun ppf s -> Fmt.fprintf ppf "%s" s)
        m ppf via.monadic
    | Upper_comonadic { c_name } ->
      let m = add_named_modevar c_name in
      Fmt.fprintf ppf "past(%s)" m

  let print_raw_lower_bound ppf edge =
    match edge with
    | Lower_simple { via; name } ->
      let m = add_named_modevar name in
      With_locality.pretty_print_comonadic_morph
        (fun ppf s -> Fmt.fprintf ppf "%s" s)
        m ppf via.comonadic
    | Lower_comonadic { c_via; c_name } ->
      let m = add_named_modevar c_name in
      With_locality.pretty_print_comonadic_morph
        (fun ppf s -> Fmt.fprintf ppf "past(%s)" s)
        m ppf c_via
    | Lower_closing_over_to { cls_target; cls_src; cls_edge } ->
      let m = add_named_modevar cls_edge.name in
      With_locality.pretty_print_comonadic_morph
        (fun ppf s -> Fmt.fprintf ppf "%s" s)
        m ppf
        (C.compose With_locality.obj_comonadic cls_src cls_target)

  type edges =
    { lower : edge_as_lower list;
      upper : edge_as_upper list
    }

  let edge_table = ref ([] : (visible_pair * edges) list)

  type boxedhead = H : 'a Desc.Var.Head.t -> boxedhead

  (* Comonadic heads of elided curry modes; edges to and from them are
     not printed. *)
  let suppressed_curry_heads = ref ([] : boxedhead list)
  let suppressed_curries = ref ([] : With_locality.lr list)
  let rejected_curries = ref ([] : With_locality.lr list)

  let heads_of_mode (m : With_locality.lr) =
    match With_locality.get_comonadic_desc m.comonadic with
    | Amode _ -> []
    | Amodevar (Amorphvar (v, _)) -> [H v]

  let mem_head : boxedhead list -> 'a Desc.Var.Head.t -> bool =
    fun heads v ->
      List.exists (fun (H u) -> Desc.Var.Head.equal u v) heads

  let reset_names () =
    names := [];
    name_subst := [];
    name_counter := 0;
    named_vars := [];
    visited_for_named_vars := [];
    suppressed_curries := [];
    rejected_curries := [];
    visible_pairs := [];
    aliased_pairs := [];
    printed_aliases := [];
    modenames := [];
    edge_table := [];
    suppressed_curry_heads := [];
    Paths.reset visible_paths;
    VarTbl.reset visible_vars;
    modename_counter := 0

  let add_visible_edges () =
    edge_table :=
      List.map (fun pair ->
        let lower = construct_edges_to pair in
        let upper = construct_edges_from pair in
        pair, { lower; upper })
        !visible_pairs

  let find_edges pair =
    match
      List.find_opt (fun (pair', _) -> eq_pair pair pair') !edge_table
    with
    | Some (_, edges) -> edges
    | None -> { lower = []; upper = [] }

  let is_relevant m =
    match pair_of_mode m with
    | { monadic = Amode _; comonadic = Amode _ } -> false
    | pair ->
      List.exists (fun r -> eq_pair pair (pair_of_mode r)) !relevant_modes

  let is_implied_curry_mode : With_locality.lr -> Curry_mode.t -> bool =
    fun m acc_mode ->
      not (is_relevant m)
      && (if is_generic_curry_mode m then List.memq m !suppressed_curries
          else equate_with_const_curry m acc_mode)

  type instance_mapping =
    { mode : With_locality.lr;
      instance : With_locality.lr }

  let has_pair pair { mode; _ } = eq_pair pair (pair_of_mode mode)

  let instantiate_modes ~level ty : instance_mapping list =
    Mode.with_copy_scope (fun copy_scope ->
      let instances = ref [] in
      let visited = ref TypeSet.empty in
      let instantiate_mode mode =
        if not (List.exists (has_pair (pair_of_mode mode)) !instances)
        then begin
          let instance =
            With_locality.instantiate ~copy_scope ~current_level:level mode
          in
          instances := { mode; instance } :: !instances
        end
      in
      let rec visit ty =
        if not (TypeSet.mem ty !visited) then begin
          visited := TypeSet.add ty !visited;
          Btype.iter_type_expr visit instantiate_mode ty
        end
      in
      visit ty;
      !instances)

  let find_mode_instance m instances =
    let pair = pair_of_mode m in
    let { instance; _ } = List.find (has_pair pair) instances in
    instance

  let equate_instances m ~instances_generic ~instances_rigid =
    let res =
      With_locality.equate
        (find_mode_instance m instances_generic)
        (find_mode_instance m instances_rigid)
    in
    assert (Result.is_ok res)

  (** We only consider a curry mode implicit if it has no upper bounds.
      This check catches modes with a variable upper bound, such as
      bounds to other curry modes. *)
  let has_upper_edges m =
    not (List.is_empty (find_edges (pair_of_mode m)).upper)

  (** Equates every mode of the generic instance that is not a curry mode
      candidate with its rigid counterpart, so that both instances match
      everywhere except at the curry modes. *)
  let equate_non_curry_modes ~instances_generic ~instances_rigid ty =
    let visited = ref [] in
    let rec visit ty =
      let px = proxy ty in
      if not (List.memq px !visited) then begin
        visited := px :: !visited;
        begin match get_desc ty with
        | Tarrow ((_, marg, mret), _, ty2, _) ->
          equate_instances marg ~instances_generic ~instances_rigid;
          begin match get_desc ty2 with
          (* The curry mode of a type alias is always printed, see
             [register_suppressed_curries] *)
          | Tarrow _
            when not (is_type_alias ty2)
                 && not (is_relevant mret)
                 && is_generic_curry_mode mret
                 && not (has_upper_edges mret) -> ()
          | _ -> equate_instances mret ~instances_generic ~instances_rigid
          end
        | _ -> ()
        end;
        printer_iter_type_expr visit (Fun.const ()) ty
      end
    in
    visit ty

  (** Registers a curry mode, and returns [true] if the curry mode can be
      hidden. *)
  let register_curry_mode ~m_generic m ~acc_mode_rigid =
    let curry_rigid =
      Curry_mode.mode ~level:With_locality.rigid_level acc_mode_rigid
    in
    let implied =
      (not (has_upper_edges m))
      && (not (List.memq m !rejected_curries))
      && Result.is_ok (With_locality.equate m_generic curry_rigid)
    in
    if implied then suppressed_curries := m :: !suppressed_curries
    else begin
      rejected_curries := m :: !rejected_curries;
      suppressed_curries :=
        List.filter (fun m' -> m' != m) !suppressed_curries
    end;
    suppressed_curry_heads :=
      List.concat_map heads_of_mode !suppressed_curries;
    implied

  let register_suppressed_curries ~instances_generic ~instances_rigid acc ty =
    let walked_type_aliases = ref [] in
    let rec register (~acc_mode, ~acc_mode_rigid) ty =
      if should_walk ~walked_type_aliases ty then begin
        let ~acc_mode, ~acc_mode_rigid =
          if is_type_alias ty then
            let acc = Curry_mode.legacy in
            ~acc_mode:acc, ~acc_mode_rigid:acc
          else ~acc_mode, ~acc_mode_rigid
        in
        let acc_of_occurrence ~arg m =
          ( ~acc_mode:(curry_mode_of_occurrence ~arg m),
            ~acc_mode_rigid:
              (curry_mode_of_occurrence ~arg m
                 ~instance:(find_mode_instance m instances_rigid)) )
        in
        match get_desc ty with
        | Tarrow ((l, marg, mret), ty1, ty2, _) ->
          let arg_acc = acc_of_occurrence ~arg:true marg in
          if is_optional l then begin
            match
              get_desc (Ctype.expand_head !printing_env (tpoly_get_mono ty1))
            with
            | Tconstr (path, [ty], _) when Path.same path Predef.path_option ->
              register arg_acc ty
            | _ -> ()
          end
          else register arg_acc ty1;
          let acc_mode = curry_acc acc_mode marg in
          let acc_mode_rigid =
            curry_acc acc_mode_rigid marg
              ~instance:(find_mode_instance marg instances_rigid)
          in
          let hidden =
            match get_desc ty2 with
            | Tarrow _ when is_type_alias ty2 -> false
            | Tarrow _ when is_relevant mret -> false
            | Tarrow _ when is_generic_curry_mode mret ->
              register_curry_mode mret
                ~m_generic:(find_mode_instance mret instances_generic)
                ~acc_mode_rigid
            | Tarrow _ -> equate_with_const_curry mret acc_mode
            | _ -> false
          in
          let acc_modes =
            if hidden then (~acc_mode, ~acc_mode_rigid)
            else acc_of_occurrence ~arg:false mret
          in
          register acc_modes ty2
        | Tpoly (ty, _) | Trepr (ty, _) | Tmod (ty, _)
        | Tquote ty | Tsplice ty ->
          register (~acc_mode, ~acc_mode_rigid) ty
        | _ ->
          let acc = Curry_mode.legacy in
          printer_iter_type_expr
            (register (~acc_mode:acc, ~acc_mode_rigid:acc))
            (Fun.const ()) ty
      end
    in
    register acc ty

  (** Decides which curry modes of [ty] are hidden. This must happen before
      printing and after the edges are computed.

      We only want to print the curry mode when it happens to be more specific
      than the curry mode implied by preceding arguments; we check this using
      the same ideas behind subsumption. *)
  let suppress_curry_modes ~base ty =
    (* Instantiate each mode at [generic_level]. *)
    let instances_generic =
      instantiate_modes ~level:With_locality.generic_level ty
    in
    (* Instantiate each mode at [rigid_level]: this is used to construct a
       rigid implied curry mode. *)
    let instances_rigid =
      instantiate_modes ~level:With_locality.rigid_level ty
    in
    (* Link each non-curry mode (e.g. argument modes) between the two
       instances. *)
    equate_non_curry_modes ~instances_generic ~instances_rigid ty;
    (* [register_suppressed_curries] walks [ty] as the printer does, threading
       the curry accumulator along with its rigid instance. A generic curry
       mode is hidden when the type with the curry mode replaced by the one
       implied by the accumulator is as general. *)
    register_suppressed_curries ~instances_generic ~instances_rigid
      (~acc_mode:base, ~acc_mode_rigid:base) ty

  let print_raw_constraints { lo; hi } ppf pair =
    let { lower = edges_lower; upper = edges_upper } = find_edges pair in
    let not_suppressed h = not (mem_head !suppressed_curry_heads h) in
    let edges_upper =
      List.filter
        (function
          | Upper_comonadic { c_name = Comonadic_name { target; _ }; _ } ->
            not_suppressed target
          | Upper_comonadic { c_name = Simple_name _; _ }
          | Upper_simple _ -> true)
        edges_upper
    in
    let edges_lower =
      List.filter
        (function
          | Lower_comonadic { c_name = Comonadic_name { src; _ }; _ } ->
            not_suppressed src
          | Lower_comonadic { c_name = Simple_name _; _ }
          | Lower_simple _ | Lower_closing_over_to _ -> true)
        edges_lower
    in
    if List.is_empty edges_lower && List.is_empty edges_upper
       && lo = "" && hi = ""
    then begin
      let name =
        construct_name pair
          { monadic = C.id; comonadic = C.id }
          pair
      in
      Fmt.fprintf ppf "%s" (add_named_modevar name)
    end
    else begin
      let pp_sep sep ppf () =
        Fmt.fprintf ppf "%s" sep
      in
      let pp_bounds pp sep extra ppf items =
        match items, extra with
        | [], "" -> ()
        | [], s -> Fmt.fprintf ppf "%s" s
        | l, "" ->
          Fmt.pp_print_list
            ~pp_sep:(pp_sep sep) pp ppf l
        | l, s ->
          Fmt.fprintf ppf "%a%s%s"
            (Fmt.pp_print_list
               ~pp_sep:(pp_sep sep) pp)
            l sep s
      in
      let has_upper =
        not (List.is_empty edges_upper) || hi <> ""
      in
      let has_lower =
        not (List.is_empty edges_lower) || lo <> ""
      in
      let constraints =
        Fmt.asprintf "[%s%a%s%s%a]"
          (if has_upper then "< " else "")
          (pp_bounds print_raw_upper_bound
             " & " hi)
          edges_upper
          (if has_upper && has_lower
           then " " else "")
          (if has_lower then "> " else "")
          (pp_bounds print_raw_lower_bound
             " | " lo)
          edges_lower
      in
      if is_aliased pair then begin
        let alias = new_mode_name () in
        printed_aliases := (pair, alias) :: !printed_aliases;
        Fmt.fprintf ppf "(%s as '%s)" constraints alias
      end
      else Fmt.fprintf ppf "%s" constraints
    end

  let name_of_modes (modes : With_locality.lr) =
    let pair = pair_of_mode modes in
    if not (mem_pair pair !visible_pairs) then
      fatal_error "Out_type.name_of_modes: modes not registered by reserve";
    if List.exists (fun (H v) -> mem_head !suppressed_curry_heads v)
         (heads_of_mode modes)
    then
      fatal_error "Out_type.name_of_modes: printing an elided curry mode";
    match
      List.find_opt (fun (pair', _) -> eq_pair pair pair') !printed_aliases
    with
    | Some (_, alias) -> "'" ^ alias
    | None ->
      let bounds = construct_raw_bounds pair in
      Fmt.asprintf "%a" (print_raw_constraints bounds) pair

  let substitute ty =
    match List.assq ty !name_subst with
    | ty' -> ty'
    | exception Not_found -> ty

  let add_subst subst =
    name_subst :=
      List.map (fun (t1,t2) -> Transient_expr.repr t1, Transient_expr.repr t2)
        subst
      @ !name_subst

  let rec new_name () =
    let name = Misc.letter_of_int !name_counter in
    incr name_counter;
    if name_is_already_used name then new_name () else name

  let rec new_weak_name ty () =
    let name = "weak" ^ Int.to_string !weak_counter in
    incr weak_counter;
    if name_is_already_used name then new_weak_name ty ()
    else begin
        named_weak_vars := String.Set.add name !named_weak_vars;
        weak_var_map := TypeMap.add ty name !weak_var_map;
        name
      end

  let new_var_name ~non_gen ty () =
    if non_gen then new_weak_name ty ()
    else new_name ()

  let name_of_type name_generator t =
    (* We've already been through repr at this stage, so t is our representative
       of the union-find class. *)
    let t = substitute t in
    try List.assq t !names with Not_found ->
      try TransientTypeMap.find t !weak_var_map with Not_found ->
      let name =
        match t.desc with
          Tvar { name = Some name } | Tunivar { name = Some name } ->
            (* Some part of the type we've already printed has assigned another
             * unification variable to that name. We want to keep the name, so
             * try adding a number until we find a name that's not taken. *)
            let available name =
              List.for_all
                (fun (_, name') -> name <> name')
                !names
            in
            if available name then name
            else
              let suffixed i = name ^ Int.to_string i in
              let i = Misc.find_first_mono (fun i -> available (suffixed i)) in
              suffixed i
        | _ ->
            (* No name available, create a new one *)
            name_generator ()
      in
      (* Exception for type declarations *)
      if name <> "_" then names := (t, name) :: !names;
      name

  let check_name_of_type ~non_gen px =
    let name_gen = new_var_name ~non_gen (Transient_expr.type_expr px) in
    ignore(name_of_type name_gen px)

  let remove_names tyl =
    let tyl = List.map substitute tyl in
    names := List.filter (fun (ty,_) -> not (List.memq ty tyl)) !names

  let with_local_names f =
    let old_names = !names in
    let old_subst = !name_subst in
    names      := [];
    name_subst := [];
    try_finally
      ~always:(fun () ->
        names      := old_names;
        name_subst := old_subst)
      f

  let refresh_weak () =
    let refresh t name (m,s) =
      if is_non_gen Type_scheme t then
        begin
          TypeMap.add t name m,
          String.Set.add name s
        end
      else m, s in
    let m, s =
      TypeMap.fold refresh !weak_var_map (TypeMap.empty ,String.Set.empty) in
    named_weak_vars := s;
    weak_var_map := m

  let reserve_with_base ?spine ~base ty =
    normalize_type ty;
    add_named_vars spine ty;
    if mode_polymorphism_printing_enabled () then begin
      type_aliases := !aliases_of_type ?spine ty;
      register_visible_modes spine ty;
      add_visible_paths ();
      add_visible_edges ();
      suppress_curry_modes ~base ty
    end

  let reserve ?spine ty =
    reserve_with_base ?spine ~base:Curry_mode.legacy ty
end

module Aliases = struct
  let visited_objects = ref ([] : transient_expr list)
  let aliased = ref ([] : transient_expr list)
  let delayed = ref ([] : transient_expr list)
  let printed_aliases = ref ([] : transient_expr list)

(* [printed_aliases] is a subset of [aliased] that records only those aliased
   types that have actually been printed; this allows us to avoid naming loops
   that the user will never see. *)

  let is_delayed t = List.memq t !delayed

  let remove_delay t =
    if is_delayed t then
      delayed := List.filter ((!=) t) !delayed

  let add_delayed t =
    if not (is_delayed t) then delayed := t :: !delayed

  let is_aliased_proxy px = List.memq px !aliased
  let is_printed_proxy px = List.memq px !printed_aliases

  let add_proxy px =
    if not (is_aliased_proxy px) then
      aliased := px :: !aliased

  let add ty = add_proxy (proxy ty)

  let add_printed_proxy ~non_gen px =
    Variable_names.check_name_of_type ~non_gen px;
    printed_aliases := px :: !printed_aliases

  let mark_as_printed px =
     if is_aliased_proxy px then (add_printed_proxy ~non_gen:false) px

  let add_printed ty = add_printed_proxy (proxy ty)

  let aliasable ty =
    match get_desc ty with
      Tvar _ | Tunivar _ | Tpoly _ | Trepr _ -> false
    | Tconstr (p, _, _) ->
        not (is_nth (snd (best_type_path p)))
    | _ -> true

  let should_visit_object ty =
    match get_desc ty with
    | Tvariant row -> not (static_row row)
    | Tobject _ -> opened_object ty
    | _ -> false

  let rec mark_loops_rec visited spine ty =
    let px = proxy ty in
    if List.memq px visited && aliasable ty then add_proxy px else
      let tty = Transient_expr.repr ty in
      let visited = px :: visited in
      match tty.desc with
      | Tvariant _ | Tobject _ ->
          if List.memq px !visited_objects then add_proxy px else begin
            if should_visit_object ty then
              visited_objects := px :: !visited_objects;
            printer_iter_shown_type_expr spine (mark_loops_rec visited)
              (Fun.const ()) ty
          end
      | Tpoly(_, tyl) ->
          List.iter add tyl;
          printer_iter_shown_type_expr spine (mark_loops_rec visited)
            (Fun.const ()) ty
      | _ ->
          printer_iter_shown_type_expr spine (mark_loops_rec visited)
            (Fun.const ()) ty

  let mark_loops ?spine ty =
    mark_loops_rec [] spine ty

  (** [aliases_of ty] returns the types that [mark_loops ty] marks as aliased,
      without modifying the current state *)
  let aliases_of ?spine ty =
    protect_refs [R (visited_objects, []); R (aliased, [])]
      (fun () -> mark_loops ?spine ty; !aliased)

  let reset () =
    visited_objects := []; aliased := []; delayed := []; printed_aliases := []

end

let () = aliases_of_type := Aliases.aliases_of

let prepare_type_with_base base ty =
  Variable_names.reserve_with_base ~base ty;
  Aliases.mark_loops ty

let prepare_type ty = prepare_type_with_base Curry_mode.legacy ty


let reset_except_conflicts () =
  Variable_names.reset_names (); Aliases.reset (); Internal_names.reset ()

let reset () =
  Ident_conflicts.reset ();
  reset_except_conflicts ()

let prepare_for_printing_with_base ~base tyl =
  reset_except_conflicts ();
  List.iter (prepare_type_with_base base) tyl

let prepare_for_printing tyl =
  prepare_for_printing_with_base ~base:Curry_mode.legacy tyl

let add_type_to_preparation = prepare_type

(* Disabled in classic mode when printing an unification error *)
let print_labels = ref true
let with_labels b f = Misc.protect_refs [R (print_labels,b)] f

(* Whether to expand [eval] and [box] in types for reductions before printing.
   Disabled when printing errors, as they usually contain an expansion trace. *)
let print_reduced_abbrevs = ref true
let with_reduced_abbrevs b f = Misc.protect_refs [R (print_reduced_abbrevs,b)] f

let out_jkind_of_const_jkind env jkind =
  Ojkind_const (Jkind.Const.to_out_jkind_const env jkind)

(* CR layouts v2.8: This is just like [Jkind.format], and likely needs to
   be overhauled with [with]-types. Internal ticket 5096. *)
let rec out_jkind_of_desc env (desc : 'd Jkind.Desc.t) =
  match desc.base with
  | Layout (Sort (Var n, sa)) ->
    Ojkind_var ("'_representable_layout_" ^
                Int.to_string (Jkind.Sort.Var.get_print_number n),
                Jkind.Scannable_axes.to_string_list sa)
  (* Analyze structure (products, addressability, and boxes) before calling
     [get_const]: the machinery in [Jkind.Const.to_out_jkind_const] works
     better for atomic layouts. *)
  | Layout (Product lays) ->
    Ojkind_product (List.map (out_jkind_of_ampersand_component env desc) lays)
  | Layout (Addressable lay) when Option.is_none (Jkind.Desc.get_const desc) ->
    if Jkind.Layout.is_surely_addressable_flat lay then
      out_jkind_of_desc env { desc with base = Layout lay }
    else
      Ojkind_addressable (out_jkind_of_desc env { desc with base = Layout lay })
  (* While we need to handle the non-constant case here, we prefer the
     fallthrough to [Jkind.Const.to_out_jkind_const] otherwise, which puts the
     mod- and with-bounds outside the layout *)
  | Layout (Box (lay, sa)) when Option.is_none (Jkind.Desc.get_const desc) ->
    Ojkind_box (out_jkind_of_desc env { desc with base = Layout lay },
                Jkind.Scannable_axes.to_string_list sa)
  | _ -> match Jkind.Desc.get_const desc with
    | Some c -> out_jkind_of_const_jkind env c
    | None -> assert false (* handled above *)

and out_jkind_of_ampersand_component env (desc : 'd Jkind.Desc.t)
      (layout : Jkind.Sort.Flat.t Jkind.Layout.t) =
  let out_jkind_of_desc layout =
    out_jkind_of_desc env { desc with base = Layout layout }
  in
  if Jkind.Layout.is_surely_addressable_flat layout
  then out_jkind_of_desc (Jkind.Layout.strip_head_addressable_flat layout)
  else Ojkind_inherit (out_jkind_of_desc layout)

let out_jkind_of_jkind env jkind = out_jkind_of_desc env (Jkind.get jkind)

(* returns None for [value], according to (C2.1) from
   Note [When to print jkind annotations] *)
(* CR layouts v2.8: This should use the annotation in the jkind, if there
   is one. But first that annotation needs to be in Typedtree, not in
   Parsetree. Internal ticket 4435. *)
let out_jkind_option_of_jkind ~ignore_null env jkind =
  let desc = Jkind.get jkind in
  let elide =
    Jkind.is_value_for_printing ~ignore_null env jkind (* C2.1 *)
    || (match desc.base with
        | Layout (Sort (Var _, _)) -> not !Clflags.verbose_types (* X1 *)
        | _ -> false)
  in
  if elide then None else Some (out_jkind_of_desc env desc)

let alias_nongen_row mode px ty =
    match get_desc ty with
    | Tvariant _ | Tobject _ ->
        if is_non_gen mode (Transient_expr.type_expr px) then
          Aliases.add_proxy px
    | _ -> ()

let outcome_label : Types.arg_label -> Outcometree.arg_label = function
  | Nolabel -> Nolabel
  | Labelled l -> Labelled l
  | Optional l -> Optional l
  | Position l -> Position l

(** Un-interpret modalities back to outcome tree. Takes the mutability and
    attributes on the field and removes mutable-implied modalities
    accordingly. *)
let tree_of_modalities mut t =
  t
  |> Typemode.least_modalities ~include_implied:false ~mut
  |> Typemode.sort_dedup_modalities
  |> List.map (fun (Atom (ax, m) : Modality.atom) ->
      Fmt.asprintf "%a" (Modality.Per_axis.print ax) m)

let out_modalities_of_mod_bounds mod_bounds =
  Typemode.untransl_mod_bounds mod_bounds

let tree_of_modes_const (modes : Mode.With_locality.Const.t) =
  (* Step 1: Compute the modes to print *)
  let diff =
    let implied = Mode.Const.erase_implications modes in
    let diff =
      Mode.With_locality.Const.diff
        modes
        Mode.With_locality.Const.legacy
    in
    { diff with
      forkable = implied.forkable;
      yielding = implied.yielding;
      contention = implied.contention;
      portability = implied.portability }
  in
  (* Step 2: Print the modes *)
  List.filter_map
    (fun (Mode.With_locality.Axis.P ax) ->
      diff
      |> Mode.With_locality.Const.Option.proj ax
      |> Option.map
           (Fmt.asprintf "%a" (Mode.With_locality.Const.print_axis ax)))
    Mode.With_locality.Axis.all

let tree_of_modes : With_locality.lr -> Curry_mode.t -> string list =
  fun modes acc ->
    match acc with
    | Variable _ ->
      [ (Fmt.asprintf "%s"
            (Variable_names.name_of_modes modes))]
    | Const { mode = c; _ } -> tree_of_modes_const c

(** The modal context on a type when printing it. This is to reproduce the mode
    currying logic in [typetexp.ml], so that parsing and printing roundtrip. *)
type modal =
  | Arrow_return of
    { acc : Curry_mode.t;
      mode : Mode.With_locality.lr; }
    (** This is the RHS (say [r]) of an arrow type, where [mode] is the real
        mode of [r]. and:
    - If [r] is also an arrow type, then [acc] is how users would interpret
      [r]'s mode, if [r] doesn't have any parens aound it.
    - If [r] is not an arrow type, in which case [acc] is meaningless.

    The callee is responsible for printing the type with the modes, with parens
    if needed.

    Note that if [r] is an aliased type (e.g., [(int -> 'r) as 'r]), it will be
    treated as NOT an arrow type, to align with the currying logic in
    [typetexp.ml].

    If [r] is [Tpoly (Tarrow_, [])], it will be treated as NOT an arrow type.
    This gives tedious (but still correct) printing. *)

  | Other of Curry_mode.t
    (** In other cases, the caller has already printed the modes (as the
        constructor argument) on the type. *)

type typobject_repr = { fields : (string * type_expr) list; open_row : bool }

type typvariant_repr = {
  fields : (string * bool * type_expr list) list;
  name : (Path.t * type_expr list) option;
  closed : bool;
  present : (string * row_field) list;
  all_present : bool;
  tags : string list option
}

let rec tree_of_modal_typexp pos mode modal ty =
  let ty' =
    Ctype.reduce_head ~expand_reducible_abbrevs:!print_reduced_abbrevs
      !printing_env ty
  in
  match enter_spine pos ty ty' with
  | None ->
      let elided = Otyp_stuff "..." in
      begin match modal with
      | Arrow_return _ -> Otyp_ret (Orm_any [], elided)
      | Other _ -> elided
      end
  | Some pos ->
      tree_of_shown_modal_typexp pos mode modal ty'

and tree_of_shown_modal_typexp pos mode modal ty =
  let tree_of_acc_typexp_at = tree_of_acc_typexp in
  let tree_of_modal_typexp = tree_of_modal_typexp pos in
  let tree_of_acc_typexp = tree_of_acc_typexp pos in
  let tree_of_typexp = tree_of_typexp pos in
  let tree_of_typlist = tree_of_typlist ~pos in
  let tree_of_labeled_typlist = tree_of_labeled_typlist pos in
  let tree_of_typobject = tree_of_typobject pos in
  let tree_of_package = tree_of_package pos in
  let not_arrow tree =
    match modal with
    | Arrow_return {mode; _} ->
        let acc = curry_mode_of_occurrence ~arg:false mode in
        Otyp_ret (Orm_any (tree_of_modes mode acc), tree)
    | Other _ -> tree
  in
  let px = proxy ty in
  if Aliases.is_printed_proxy px && not (Aliases.is_delayed px) then
   let non_gen = is_non_gen mode (Transient_expr.type_expr px) in
   let name = Variable_names.(name_of_type (new_var_name ~non_gen ty)) px in
   not_arrow (Otyp_var (non_gen, name)) else

  let pr_typ acc_mode =
    let tty = Transient_expr.repr ty in
    match tty.desc with
    | Tvar _ ->
        let non_gen = is_non_gen mode ty in
        let name_gen = Variable_names.new_var_name ~non_gen ty in
        Otyp_var (non_gen, Variable_names.name_of_type name_gen tty)
    | Tarrow ((l, marg, mret), ty1, ty2, _) ->
        let lab =
          if !print_labels || is_omittable l then outcome_label l
          else Nolabel
        in
        (* [marg] will contain undetermined axes. It would be imprecise if we
           don't print anything for those axes, since user would interpret that
           as legacy. The best we can do is to zap to legacy and if they do land
           at legacy, we will be able to omit printing them. *)
        let arg_acc = curry_mode_of_occurrence ~arg:true marg in
        let shown1 = is_child_shown pos ty1 in
        let t1 =
          if not shown1 then Otyp_stuff "..."
          else if is_optional l then
            match
              get_desc (Ctype.expand_head !printing_env (tpoly_get_mono ty1))
            with
            | Tconstr(path, [ty], _)
              when Path.same path Predef.path_option ->
                tree_of_acc_typexp_at (step_skipped pos ty1) mode arg_acc ty
            | _ -> Otyp_stuff "<hidden>"
          else
            tree_of_acc_typexp mode arg_acc ty1
        in
        let marg_tree = if shown1 then tree_of_modes marg arg_acc else [] in
        let acc_mode = curry_acc acc_mode marg in
        let modal = Arrow_return {acc = acc_mode; mode = mret} in
        let t2 = tree_of_modal_typexp mode modal ty2 in
        Otyp_arrow (lab, marg_tree, t1, t2)
    | Ttuple labeled_tyl ->
        Otyp_tuple (tree_of_labeled_typlist mode labeled_tyl)
    | Tunboxed_tuple labeled_tyl ->
        Otyp_unboxed_tuple (tree_of_labeled_typlist mode labeled_tyl)
    | Tconstr(p, tyl, _abbrev) ->
        let p', s = best_type_path p in
        let tyl' = apply_subst s tyl in
        if is_nth s && not (tyl'=[])
        then tree_of_typexp mode With_locality.Const.legacy (List.hd tyl')
        else begin
          Internal_names.add p';
          Otyp_constr (tree_of_path (Some Type) p', tree_of_typlist mode tyl')
        end
    | Tvariant row ->
        let { fields; name; closed; present; all_present; tags } =
          tree_of_typvariant_repr row
        in
        begin match name with
        | Some(p, tyl) when nameable_row row ->
            let (p', s) = best_type_path p in
            let id = tree_of_path (Some Type) p' in
            let args = tree_of_typlist mode (apply_subst s tyl) in
            let out_variant =
              if is_nth s then List.hd args else Otyp_constr (id, args) in
            if closed && all_present then
              out_variant
            else
              let tags =
                if all_present then None else Some (List.map fst present) in
              Otyp_variant (Ovar_typ out_variant, closed, tags)
        | _ ->
            let fields =
              List.map
                (fun (l, c, tyl) -> (l, c, tree_of_typlist mode tyl)) fields
            in
            Otyp_variant (Ovar_fields fields, closed, tags)
        end
    | Tobject (fi, nm) ->
        tree_of_typobject mode fi !nm
    | Tmod (ty, mod_bounds) ->
        Otyp_mod
          ( tree_of_acc_typexp mode acc_mode ty,
            out_modalities_of_mod_bounds mod_bounds )
    | Tquote ty ->
        wrap_printing_env_unguarded
          (Env.enter_quote !printing_env)
          (fun () -> Otyp_quote (tree_of_acc_typexp mode acc_mode ty))
    | Tsplice ty ->
        wrap_printing_env_unguarded
          (Env.enter_splice ~loc:Location.none !printing_env)
          (fun () -> Otyp_splice (tree_of_acc_typexp mode acc_mode ty))
    | Tquote_eval ty ->
        (* We use [Predef]'s [eval] as the syntax, so we need to quote [ty]. *)
        let ty = newgenty (Tquote ty) in
        let p', s = best_type_path Predef.path_eval in
        let tyl = apply_subst s [ty] in
        Internal_names.add p';
        let tyl =
          wrap_printing_env_unguarded
            (Env.enter_quote !printing_env)
            (fun () -> tree_of_typlist mode tyl)
        in
        Otyp_constr (tree_of_path (Some Type) p', tyl)
    | Tnil | Tfield _ ->
        tree_of_typobject mode ty None
    | Tsubst _ ->
        (* This case should only happen when debugging the compiler *)
        Otyp_stuff "<Tsubst>"
    | Tlink _ ->
        fatal_error "Out_type.tree_of_typexp"
    | Tpoly (ty, []) | Trepr (ty, []) ->
        tree_of_acc_typexp mode acc_mode ty
    | Tpoly (ty, tyl) ->
        (*let print_names () =
          List.iter (fun (_, name) -> prerr_string (name ^ " ")) !names;
          prerr_string "; " in *)
        let tyl = List.map Transient_expr.repr tyl in
        let old_delayed = !Aliases.delayed in
        (* Make the names delayed, so that the real type is
           printed once when used as proxy *)
        List.iter Aliases.add_delayed tyl;
        let tl = tree_of_univars tyl in
        let tr = Otyp_poly (tl, tree_of_acc_typexp mode acc_mode ty) in
        (* Forget names when we leave scope *)
        Variable_names.remove_names tyl;
        Aliases.delayed := old_delayed; tr
    | Trepr (ty, sort_vars) ->
        (* Trepr wraps a Tpoly that contains the type variables
           corresponding to the sort variables. Extract them and print. *)
        (match get_desc ty with
         | Tpoly (inner_ty, (_ :: _ as tyl))  ->
             (* Check that the sort_vars match the jkinds of tyl *)
             let sorts_match =
               match
                 List.for_all2
                   (fun sort_var ty ->
                     match get_desc ty with
                     | Tunivar { jkind } ->
                       (match Jkind.get_layout !printing_env jkind with
                        | Some layout ->
                          (match Jkind.Layout.Const.get_sort layout with
                           | Some (Jkind.Sort.Const.Univar uv) ->
                             uv == sort_var
                           | _ -> false)
                        | None -> false)
                     | _ -> false)
                   sort_vars tyl
               with
               | result -> result
               | exception Invalid_argument _ -> false
             in
             if sorts_match then begin
               let tyl = List.map Transient_expr.repr tyl in
               let old_delayed = !Aliases.delayed in
               List.iter Aliases.add_delayed tyl;
               let sort_names = tree_of_qsvs tyl in
               let tr =
                 Otyp_repr
                   (sort_names,
                    tree_of_acc_typexp_at (step_skipped pos ty)
                      mode acc_mode inner_ty)
               in
               Variable_names.remove_names tyl;
               Aliases.delayed := old_delayed;
               tr
             end else
               (* Mismatch: print Trepr and Tpoly separately *)
               tree_of_acc_typexp mode acc_mode ty
         | _ ->
             (* No type variables, just print the body *)
             tree_of_acc_typexp mode acc_mode ty)
    | Tunivar _ ->
        Otyp_var (false, Variable_names.(name_of_type new_name) tty)
    | Tpackage pack ->
        let pack = tree_of_package mode pack in
        Otyp_module pack
    | Tof_kind jkind ->
      Otyp_of_kind (out_jkind_of_desc !printing_env (Jkind.get jkind))
    | Tbox ty ->
      (* Render as if a regular Tconstr application of Predef.path_box,
         so path shortening and shadowing (e.g. [box/2]) work uniformly. *)
      let p', s = best_type_path Predef.path_box in
      let tyl' = apply_subst s [ty] in
      Internal_names.add p';
      Otyp_constr (tree_of_path (Some Type) p', tree_of_typlist mode tyl')
  in
  Aliases.remove_delay px;
  alias_nongen_row mode px ty;
  if Aliases.(is_aliased_proxy px && aliasable ty) then begin
    let non_gen = is_non_gen mode (Transient_expr.type_expr px) in
    Aliases.add_printed_proxy ~non_gen px;
    (* add_printed_alias chose a name, thus the name generator
       doesn't matter.*)
    let alias = Variable_names.(name_of_type (new_var_name ~non_gen ty)) px in
    let tree =
      Otyp_alias
        {non_gen;
         aliased = pr_typ Curry_mode.legacy;
         alias}
    in
    not_arrow tree end
  else
    match modal with
    | Arrow_return {acc; mode} ->
        let rm, acc_mode = tree_of_ret_typ_mutating acc mode ty in
        let ty = pr_typ acc_mode in
        Otyp_ret (rm, ty)
    | Other acc_mode -> pr_typ acc_mode

and tree_of_acc_typexp pos mode acc_mode ty =
  tree_of_modal_typexp pos mode (Other acc_mode) ty

and tree_of_typexp pos mode mode_with_locality ty =
  tree_of_acc_typexp pos mode (Curry_mode.const mode_with_locality) ty

and tree_of_qtv v jkind =
    (* CR layouts: We ignore nullability here to avoid needlessly printing
       ['a : value_or_null] when it's not relevant (most cases).
       Unfortunately, this makes error messages really confusing, because
       we don't consider jkind annotations. *)
  Variable_names.name_of_type Variable_names.new_name v,
  out_jkind_option_of_jkind ~ignore_null:true !printing_env jkind

and tree_of_qtvs qtvs =
  List.map (fun (v, jkind) -> tree_of_qtv v jkind) qtvs

and tree_of_univars vars =
  List.filter_map
    (fun v -> match v.desc with
       | Tunivar { jkind } -> Some (tree_of_qtv v jkind)
       | _ -> None)
    vars

(* qsvs = quantified sort variables (for Trepr) *)
(* Extract names from type variables corresponding to sort variables *)
and tree_of_qsvs qtvs =
  List.filter_map
    (fun v ->
      match v.desc with
      | Tunivar _ ->
        Some (Variable_names.name_of_type Variable_names.new_name v)
      | _ -> None)
    qtvs

and tree_of_row_field (l, f) =
  match row_field_repr f with
  | Rpresent None | Reither(true, [], _) -> (l, false, [])
  | Rpresent(Some ty) -> (l, false, [ty])
  | Reither(c, tyl, _) ->
      if c (* contradiction: constant constructor with an argument *)
      then (l, true, tyl)
      else (l, false, tyl)
  | Rabsent -> (l, false, [] (* actually, an error *))

and tree_of_typvariant_repr row =
  let Row {fields; name; closed; _} = row_repr row in
  let fields =
    if closed then
      List.filter (fun (_, f) -> row_field_repr f <> Rabsent)
        fields
    else fields in
  let present =
    List.filter
      (fun (_, f) ->
          match row_field_repr f with
          | Rpresent _ -> true
          | _ -> false)
      fields in
  let all_present = List.length present = List.length fields in
  let fields = List.map tree_of_row_field fields in
  let tags =
    if all_present then None else Some (List.map fst present) in
  { fields; name; closed; present; all_present; tags }

and tree_of_typlist ?(pos = Full) mode tyl =
  List.map (tree_of_typexp pos mode With_locality.Const.legacy) tyl

and tree_of_labeled_typlist pos mode tyl =
  List.map
    (fun (label, ty) ->
      label, tree_of_typexp pos mode With_locality.Const.legacy ty)
    tyl

and tree_of_typ_gf {ca_type=ty; ca_modalities=gf; _} =
  (tree_of_typexp Full Type With_locality.Const.legacy ty,
   tree_of_modalities Immutable gf)

(** NB: This function might mutate states; the caller is responsible for
    reverting them. *)
and tree_of_ret_typ_mutating (acc_mode : Curry_mode.t) m ty=
  match get_desc ty with
  | Tarrow _ -> begin
      (* We first try to equate [m] with the [acc_mode]; if that succeeds, we
        can omit parens and modes. *)
      if Variable_names.is_implied_curry_mode m acc_mode then begin
        (Orm_no_parens, acc_mode)
      end else begin
        (* In this branch we need to print parens. [m] might have undetermined
        axes and we adopt a similar logic to the [marg] above. *)
        let acc_mode = curry_mode_of_occurrence ~arg:false m in
        (Orm_parens (tree_of_modes m acc_mode), acc_mode)
      end
    end
  | _ ->
    let acc_mode = curry_mode_of_occurrence ~arg:false m in
    (Orm_any (tree_of_modes m acc_mode), acc_mode)

and tree_of_typobject_repr fi =
  let (fields, rest) = flatten_fields fi in
  let present_fields =
    List.fold_right
      (fun (n, k, t) l ->
          match field_kind_repr k with
          | Fpublic -> (n, t) :: l
          | _ -> l)
      fields [] in
  let sorted_fields =
    List.sort
      (fun (n, _) (n', _) -> String.compare n n') present_fields in
  let fields, open_row = tree_of_typfields rest sorted_fields in
  { fields; open_row }

and tree_of_typobject pos mode fi nm =
  match nm with
  | None ->
      let { fields; open_row } = tree_of_typobject_repr fi in
      let fields =
        List.map
          (fun (s, t) ->
            (s, tree_of_typexp pos mode With_locality.Const.legacy t))
          fields
      in
      Otyp_object {fields; open_row}
  | Some (p, _ty :: tyl) ->
      let args = tree_of_typlist ~pos mode tyl in
      let (p', s) = best_type_path p in
      assert (s = Id);
      Otyp_class (tree_of_path (Some Type) p', args)
  | _ -> fatal_error "Out_type.tree_of_typobject"

and tree_of_typfields rest = function
  | [] ->
      let open_row =
        match get_desc rest with
        | Tvar _ | Tunivar _ | Tconstr _-> true
        | Tnil -> false
        | _ -> fatal_error "typfields (1)"
      in
      ([], open_row)
  | field :: l ->
      let (fields, rest) = tree_of_typfields rest l in
      (field :: fields, rest)

and tree_of_package pos mode {pack_path; pack_cstrs} =
  { opack_path = tree_of_path (Some Module_type) pack_path;
    opack_cstrs =
      List.map
        (fun (li, ty) ->
           (String.concat "." li,
            tree_of_typexp pos mode With_locality.Const.legacy ty))
        pack_cstrs }

let tree_of_acc_typexp ?spine ~base mode ty =
  let pos = match spine with None -> Full | Some s -> Root s in
  (* [tree_of_typexp] mutates state, which we need to backtrack. *)
  wrap_mutation (fun () -> tree_of_acc_typexp pos mode base ty)

let tree_of_acc_typexp ?spine ~base mode ty =
  (* CR metaprogramming jbachurski: Remove this [Env.enter_future] hack once
     errors track their stage, as we should usually print at stage 0.
     See ticket 6726. *)
  if Ctype.contains_initial_stage_splice (Env.stage !printing_env :> int) ty
  then
    wrap_printing_env_unguarded
      (Env.enter_future !printing_env)
      (fun () -> tree_of_acc_typexp ?spine ~base mode ty)
  else
    tree_of_acc_typexp ?spine ~base mode ty

let tree_of_typexp ?spine ~base mode ty =
  tree_of_acc_typexp ?spine ~base:(Curry_mode.const base) mode ty

let typexp mode ppf ty =
  !Oprint.out_type ppf (tree_of_typexp ~base:With_locality.Const.legacy mode ty)

let prepared_type_expr ppf ty = typexp Type ppf ty

(* "Half-prepared" type expression: [ty] should have had its names reserved, but
   should not have had its loops marked. *)
let type_expr_with_reserved_names ppf ty =
  Aliases.reset ();
  Aliases.mark_loops ty;
  prepared_type_expr ppf ty

let prepared_type_scheme ppf ty = typexp Type_scheme ppf ty

let tree_of_type_scheme ty =
  prepare_for_printing [ty];
  tree_of_typexp ~base:With_locality.Const.legacy Type_scheme ty

(* Print one type declaration *)

let tree_of_constraints params =
  List.fold_right
    (fun ty list ->
       let ty' = unalias ty in
       if proxy ty != proxy ty' then
         let base = With_locality.Const.legacy in
         let tr = tree_of_typexp ~base Type_scheme ty in
         (tr, tree_of_typexp ~base Type_scheme ty') :: list
       else list)
    params []

let filter_params tyl =
  let params =
    List.fold_left
      (fun tyl ty ->
        if List.exists (eq_type ty) tyl
        then newty2 ~level:generic_level (Ttuple [None, ty]) :: tyl
        else ty :: tyl)
      (* Two parameters might be identical due to a constraint but we need to
         print them differently in order to make the output syntactically valid.
         We use [Ttuple [ty]] because it is printed as [ty]. *)
      (* Replacing fold_left by fold_right does not work! *)
      [] tyl
  in List.rev params

let prepare_type_constructor_arguments args =
  List.iter prepare_type (tys_of_constr_args args)

(* returns an empty list if no variables in the list have a jkind annotation *)
let zap_qtvs_if_boring qtvs =
  if List.exists (fun (_v, l) -> Option.is_some l) qtvs
  then qtvs
  else []

(* Extract the generalized free type variables of [tyl] with their jkinds, as
   [(var, jkind)], in order of appearance. *)
let extract_qtvs tyl =
  let fvs = Ctype.free_non_row_variables_of_list tyl in
  (* The [Ctype.free*variables] family of functions returns the free
     variables in reverse order they were encountered in the list of types.
  *)
  let fvs = List.rev fvs in
  let tfvs = List.map Transient_expr.repr fvs in
  List.filter_map (fun v ->
       match v.desc with
       | Tvar { jkind } when v.level = generic_level -> Some (v, jkind)
       | _ -> None)
    tfvs

let param_jkind ty =
  match get_desc ty with
  | Tvar { jkind; _ } | Tunivar { jkind; _ } ->
     out_jkind_option_of_jkind ~ignore_null:false !printing_env jkind
  | _ -> None (* this is (C2.2) from Note [When to print jkind annotations] *)

let tree_of_label l =
  let mut =
    match l.ld_mutable with
    | Mutable { mode; atomic } ->
        let atomic =
          match atomic with
          | Atomic -> Atomic
          | Nonatomic -> Nonatomic
        in
        let mut =
          let open With_regionality.Comonadic in
          match equate mode legacy with
          | Ok () -> Om_mutable (None, atomic)
          | Error _ -> Om_mutable (Some "<non-legacy>", atomic)
        in
        mut
    | Immutable -> Om_immutable
  in
  let ld_modalities = tree_of_modalities l.ld_mutable l.ld_modalities in
  {
    olab_name = Ident.name l.ld_id;
    olab_inherit = l.ld_inherit;
    olab_mut = mut;
    olab_type = tree_of_typexp ~base:With_locality.Const.legacy Type l.ld_type;
    olab_modalities = ld_modalities;
  }

let tree_of_constructor_arguments = function
  | Cstr_tuple l -> List.map tree_of_typ_gf l
  | Cstr_record l -> [ Otyp_record (List.map tree_of_label l), [] ]

let extension_constructor_args_and_ret_type_subtree args ret_type =
  match ret_type with
  | None -> (tree_of_constructor_arguments args, None)
  | Some res ->
      let out_ret = tree_of_typexp ~base:With_locality.Const.legacy Type res in
      let out_args = tree_of_constructor_arguments args in
      let qtvs =
        (res :: tys_of_constr_args args)
        |> extract_qtvs
        |> tree_of_qtvs |> zap_qtvs_if_boring
      in
      (out_args, Some (qtvs, out_ret))

let tree_of_single_constructor ~immediate_all_void cd =
  let name = Ident.name cd.cd_id in
  let args, ret =
    extension_constructor_args_and_ret_type_subtree cd.cd_args cd.cd_res
  in
  {
      ocstr_name = name;
      ocstr_args = args;
      ocstr_return_type = ret;
      ocstr_immediate_all_void = immediate_all_void;
  }

(* When printing GADT constructor, we need to forget the naming decision we took
  for the type parameters and constraints. Indeed, in
  {[
  type 'a t = X: 'a -> 'b t
   ]}
  It is fine to print both the type parameter ['a] and the existentially
  quantified ['a] in the definition of the constructor X as ['a]
 *)
let tree_of_constructor_in_decl ~immediate_all_void cd =
  match cd.cd_res with
  | None -> tree_of_single_constructor ~immediate_all_void cd
  | Some _ ->
      Variable_names.with_local_names
        (fun () -> tree_of_single_constructor ~immediate_all_void cd)

let prepare_decl id decl =
  let params = filter_params decl.type_params in
  begin match decl.type_manifest with
  | Some ty ->
      let vars = free_variables ty in
      List.iter
        (fun ty ->
          match get_desc ty with
          | Tvar { name = Some "_"; jkind }
              when List.exists (eq_type ty) vars ->
            set_type_desc ty (Tvar {name = None; jkind})
          | _ -> ())
        params
  | None -> ()
  end;
  List.iter Aliases.add params;
  List.iter prepare_type params;
  List.iter (Aliases.add_printed ~non_gen:false) params;
  let ty_manifest =
    match decl.type_manifest with
    | None -> None
    | Some ty ->
        let ty =
          (* Special hack to hide variant name *)
          match get_desc ty with
            Tvariant row ->
              begin match row_name row with
                Some (Pident id', _) when Ident.same id id' ->
                  newgenty (Tvariant (set_row_name row None))
              | _ -> ty
              end
          | _ -> ty
        in
        prepare_type ty;
        Some ty
  in
  begin match decl.type_kind with
  | Type_abstract _ -> ()
  | Type_variant (cstrs, _rep,_umc) ->
      List.iter
        (fun c ->
           prepare_type_constructor_arguments c.cd_args;
           Option.iter prepare_type c.cd_res)
        cstrs
  | Type_record(l, _rep,_umc) ->
      List.iter (fun l -> prepare_type l.ld_type) l
  | Type_record_unboxed_product(l, _rep,_umc) ->
      List.iter (fun l -> prepare_type l.ld_type) l
  | Type_open -> ()
  end;
  ty_manifest, params

let tree_of_type_decl id decl =
  let ty_manifest, params = prepare_decl id decl in
  let type_param ot_variance ot_injectivity ot_rec ot_jkind =
    function
    | Otyp_var (ot_non_gen, ot_name) ->
        {ot_non_gen; ot_name;
         ot_variance; ot_injectivity; ot_rec; ot_jkind}
    | _ ->
        {ot_non_gen=false; ot_name="?";
         ot_variance; ot_injectivity; ot_rec; ot_jkind}
  in
  let type_defined decl =
    let abstr =
      match decl.type_kind with
        Type_abstract _ ->
          decl.type_manifest = None || decl.type_private = Private
      | Type_record _ ->
          decl.type_private = Private
      | Type_record_unboxed_product _ ->
          decl.type_private = Private
      | Type_variant (tll, _rep,_umc) ->
          decl.type_private = Private ||
          List.exists (fun cd -> cd.cd_res <> None) tll
      | Type_open ->
          decl.type_manifest = None
    in
    let vari =
      List.map2
        (fun ty v ->
          let is_var = is_Tvar ty in
          let ot_variance, ot_injectivity =
            if !Clflags.print_variance || abstr || not is_var then
              let inj =
                !Clflags.print_variance && Variance.mem Inj v ||
                type_kind_is_abstract decl && Variance.mem Inj v &&
                match decl.type_manifest with
                | None -> true
                | Some ty -> (* only abstract or private row types *)
                    decl.type_private = Private &&
                    Btype.is_constr_row
                      ~allow_ident:true (Btype.row_of_type ty)
              and (co, cn) = Variance.get_upper v in
              let ot_variance =
                match co, cn with
                | false, false -> Bivariant
                | true, false -> Covariant
                | false, true -> Contravariant
                | true, true -> NoVariance
              in
              let ot_injectivity =
                if inj then Injective else NoInjectivity
              in
              (ot_variance, ot_injectivity)
            else (NoVariance, NoInjectivity)
          in
          let ot_rec =
            let has_public_manifest =
              decl.type_manifest <> None && decl.type_private = Public
            in
            not has_public_manifest
            && not (Variance.mem May_noncontractive v)
          in
          ot_variance, ot_injectivity, ot_rec)
        decl.type_params decl.type_variance
    in
    let mk_param ty (ot_variance, ot_injectivity, ot_rec) =
      let jkind = param_jkind ty in
      type_param ot_variance ot_injectivity ot_rec
        jkind (tree_of_typexp ~base:With_locality.Const.legacy Type ty)
    in
    (Ident.name id,
     List.map2 mk_param params vari)
  in
  let tree_of_manifest ty1 =
    match ty_manifest with
    | None -> ty1
    | Some ty ->
        Otyp_manifest
          (tree_of_typexp ~base:With_locality.Const.legacy Type ty, ty1)
  in
  let (name, args) = type_defined decl in
  let constraints = tree_of_constraints params in
  let ty, priv, unboxed, or_null_attribute, unsafe_mode_crossing =
    match decl.type_kind with
    | Type_abstract _ ->
        begin match ty_manifest with
        | None -> (Otyp_abstract, Public, false, None, false)
        | Some ty ->
            tree_of_typexp ~base:With_locality.Const.legacy Type ty,
            decl.type_private, false, None, false
        end
    | Type_variant (cstrs, rep, umc) ->
        let unboxed =
          match rep with
          | Variant_unboxed -> true
          | Variant_boxed _ | Variant_extensible | Variant_with_null -> false
        in
        let or_null_attribute =
          if Builtin_attributes.has_or_null decl.type_attributes then
            Some "or_null"
          else if Builtin_attributes.has_or_null_reexport decl.type_attributes
          then Some "or_null_reexport"
          else None
        in
        let immediate_all_void idx =
          match rep with
          | Variant_boxed layouts -> begin
              match layouts.(idx) with
              | Cstr_layout_known { shape = Constructor_immediate_all_void; _ }
                -> true
              | Cstr_layout_known
                  { shape =
                      ( Constructor_uniform_value
                      | Constructor_mixed _ | Constructor_undetermined
                      | Constructor_variable _ );
                    _ }
              | Cstr_layout_undetermined -> false
            end
          | Variant_unboxed | Variant_extensible | Variant_with_null -> false
        in
        tree_of_manifest
          (Otyp_sum
             (List.mapi
                (fun idx cd ->
                   let immediate_all_void = immediate_all_void idx in
                   tree_of_constructor_in_decl ~immediate_all_void cd)
                cstrs)),
        decl.type_private,
        unboxed,
        or_null_attribute,
        (Option.is_some umc)
    | Type_record(lbls, rep, umc) ->
        tree_of_manifest (Otyp_record (List.map tree_of_label lbls)),
        decl.type_private,
        (match rep with Record_unboxed -> true | _ -> false),
        None,
        (Option.is_some umc)
    | Type_record_unboxed_product(lbls,
                                  (Record_unboxed_product
                                  | Record_unboxed_product_undetermined
                                  | Record_unboxed_product_variable _),
                                  umc) ->
        tree_of_manifest
          (Otyp_record_unboxed_product (List.map tree_of_label lbls)),
        decl.type_private,
        false,
        None,
        (Option.is_some umc)
    | Type_open ->
        tree_of_manifest Otyp_open,
        decl.type_private,
        false,
        None,
        false
  in
  (* The algorithm for setting [lay] here is described as Case (C1) in
     Note [When to print jkind annotations] *)
  let is_value =
    Jkind.is_value_for_printing ~ignore_null:false !printing_env decl.type_jkind
  in
  let otype_jkind =
    match ty, is_value, unsafe_mode_crossing with
    | (Otyp_abstract, false, _) | (_, _, true) ->
        (* The two cases of (C1) from the Note correspond to Otyp_abstract.
           Anything but the default must be user-written, so we print the
           user-written annotation. *)
        (* unsafe_mode_crossing corresponds to C1.2 *)
        Some (out_jkind_of_desc !printing_env (Jkind.get decl.type_jkind))
    | _ -> None (* other cases have no jkind annotation *)
  in
  let otype_attributes =
    if unsafe_mode_crossing
    then [{ oattr_name = "unsafe_allow_any_mode_crossing" }]
    else []
  in
  { otype_name = name;
    otype_params = args;
    otype_type = ty;
    otype_private = priv;
    otype_jkind;
    otype_unboxed = unboxed;
    otype_or_null_attribute = or_null_attribute;
    otype_cstrs = constraints;
    otype_attributes }

let add_type_decl_to_preparation id decl =
   ignore @@ prepare_decl id decl

let tree_of_prepared_type_decl id decl =
  tree_of_type_decl id decl

let tree_of_type_decl id decl =
  reset_except_conflicts();
  tree_of_type_decl id decl

let add_constructor_to_preparation c =
  prepare_type_constructor_arguments c.cd_args;
  Option.iter prepare_type c.cd_res

let prepared_constructor ppf c =
  !Oprint.out_constr ppf
    (tree_of_single_constructor ~immediate_all_void:false c)


let tree_of_type_declaration id decl rs =
  Osig_type (tree_of_type_decl id decl, tree_of_rec rs)

let tree_of_prepared_type_declaration id decl rs =
  Osig_type (tree_of_prepared_type_decl id decl, tree_of_rec rs)

let add_type_declaration_to_preparation id decl =
  add_type_decl_to_preparation id decl

let prepared_type_declaration id ppf decl =
  !Oprint.out_sig_item ppf
    (tree_of_prepared_type_declaration id decl Trec_first)


(* When printing extension constructor, it is important to ensure that
after printing the constructor, we are still in the scope of the constructor.
For GADT constructor, this can be done by printing the type parameters inside
their own isolated scope. This ensures that in
{[
   type 'b t += A: 'b -> 'b any t
]}
the type parameter `'b` is not bound when printing the type variable `'b` from
the constructor definition from the type parameter.

Contrarily, for non-gadt constructor, we must keep the same scope for
the type parameters and the constructor because a type constraint may
have changed the name of the type parameter:
{[
type -'a t = .. constraint <x:'a. 'a t -> 'a> = 'a
(* the universal 'a is here to steal the name 'a from the type parameter *)
type 'a t = X of 'a
]} *)
let add_extension_constructor_to_preparation ext =
  let ty_params = filter_params ext.ext_type_params in
  List.iter Aliases.add ty_params;
  List.iter prepare_type ty_params;
  prepare_type_constructor_arguments ext.ext_args;
  Option.iter prepare_type ext.ext_ret_type

let prepared_tree_of_extension_constructor
   id ext es
  =
  let ty_name = Path.name ext.ext_type_path in
  let ty_params = filter_params ext.ext_type_params in
  let type_param =
    function
    | Otyp_var (_, id) -> id
    | _ -> "?"
  in
  let param_scope f =
    match ext.ext_ret_type with
    | None ->
        (* normal constructor: same scope for parameters and the constructor *)
        f ()
    | Some _ ->
        (* gadt constructor: isolated scope for the type parameters *)
        Variable_names.with_local_names f
  in
  let ty_params =
    param_scope
      (fun () ->
         List.iter (Aliases.add_printed ~non_gen:false) ty_params;
         List.map
           (fun ty ->
              type_param
                (tree_of_typexp ~base:With_locality.Const.legacy Type ty))
           ty_params
      )
  in
  let name = Ident.name id in
  let args, ret =
    extension_constructor_args_and_ret_type_subtree
      ext.ext_args
      ext.ext_ret_type
  in
  let ext =
    { oext_name = name;
      oext_type_name = ty_name;
      oext_type_params = ty_params;
      oext_args = args;
      oext_ret_type = ret;
      oext_private = ext.ext_private }
  in
  let es =
    match es with
        Text_first -> Oext_first
      | Text_next -> Oext_next
      | Text_exception -> Oext_exception
  in
    Osig_typext (ext, es)

let tree_of_extension_constructor id ext es =
  reset_except_conflicts ();
  add_extension_constructor_to_preparation ext;
  prepared_tree_of_extension_constructor id ext es

let prepared_extension_constructor id ppf ext =
  !Oprint.out_sig_item ppf
    (prepared_tree_of_extension_constructor id ext Text_first)

let maybe_val_poly_shorthand lpoly_vars qtvs =
  let module Sort_const = Jkind.Sort.Const in
  let same_genvar a b =
    Sort_const.equal (Sort_const.genvar a) (Sort_const.genvar b)
  in
  let top_genvar (_, jkind) =
    match Jkind.get_layout !printing_env jkind with
    | Some layout ->
      (match Jkind.Layout.Const.get_sort layout with
       | Some (Sort_const.Genvar v) -> Some v
       | _ -> None)
    | None -> None
  in
  let matched_genvars, unmatched =
    List.partition_map
      (fun q -> match top_genvar q with Some v -> Left v | None -> Right q)
      qtvs
  in
  let no_genvar (_, jkind) =
    match Jkind.get_layout !printing_env jkind with
    | Some layout -> not (Jkind.Layout.Const.has_genvar layout)
    | None -> true
  in
  if (not (List.is_empty lpoly_vars))
     && List.equal same_genvar matched_genvars lpoly_vars
     && List.for_all no_genvar unmatched
  then Some unmatched
  else None

(* Print a value declaration *)

let tree_of_value_description id decl =
  (* Format.eprintf "@[%a@]@." raw_type_expr decl.val_type; *)
  let id = Ident.name id in
  wrap_mutation (fun () ->
  let moda =
    if Mode.Modality.is_undefined decl.val_modalities then
      Mode.Modality.Const.id
    else
      Ctype.zap_modalities_to_floor_if_modes_enabled_at Alpha
        decl.val_modalities
  in
  let base =
    Mode.Modality.Const.apply_const moda Mode.With_regionality.Const.legacy
    |> Mode.Const.value_to_alloc_r2l
  in
  let base =
    match decl.val_kind with
    | Val_prim _ -> Curry_mode.primitive base
    | Val_reg _ | Val_mut _ | Val_ivar _ | Val_self _ | Val_anc _ ->
      Curry_mode.const base
  in
  let () = prepare_for_printing_with_base ~base [decl.val_type] in
  let ty = tree_of_acc_typexp ~base Type_scheme decl.val_type in
  (* Important: process the fvs *after* the type; tree_of_type_scheme
     resets the naming context *)
  let oval_poly, qsvs, qtvs =
    let lpoly_vars = Lpoly.get_exn decl.val_lpoly in
    let qtvs = extract_qtvs [decl.val_type] in
    match maybe_val_poly_shorthand lpoly_vars qtvs with
    | Some unmatched ->
      true, [], tree_of_qtvs unmatched
    | None ->
      Jkind_types.Sort.print_with_genvars lpoly_vars
        (fun names ->
           false, names, zap_qtvs_if_boring (tree_of_qtvs qtvs))
  in
  let apparent_arity =
    let rec count n typ =
      match get_desc typ with
      | Tarrow (_,_,typ,_) -> count (n+1) typ
      | _ -> n
    in
    count 0 decl.val_type
  in
  let attrs =
    match Zero_alloc.get decl.val_zero_alloc with
    | Default_zero_alloc | Ignore_assert_all -> []
    | Check { strict; opt; arity; partial; custom_error_msg; loc = _; } ->
      [{ oattr_name =
           String.concat ""
             ["zero_alloc";
              if strict then " strict" else "";
              if opt then " opt" else "";
              if partial then " partial" else "";
              if arity = apparent_arity then "" else
                Printf.sprintf " arity %d" arity;
              match custom_error_msg with
              | None -> ""
              | Some msg -> Printf.sprintf " custom_error_message %S" msg
             ] }]
    | Assume { strict; never_returns_normally; arity; partial; _ } ->
      [{ oattr_name =
           String.concat ""
             ["zero_alloc assume";
              if strict then " strict" else "";
              if never_returns_normally then " never_returns_normally" else "";
              if partial then " partial" else "";
              if arity = apparent_arity then "" else
                Printf.sprintf " arity %d" arity;
             ]
       }]
  in
  let vd =
    { oval_name = id;
      oval_type = Otyp_newlayout(qsvs, Otyp_poly(qtvs, ty));
      oval_poly;
      oval_modalities = tree_of_modalities Immutable moda;
      oval_prims = [];
      oval_attributes = attrs
    }
  in
  let vd =
    match decl.val_kind with
    | Val_prim p -> Primitive.print p vd
    | _ -> vd
  in
  Osig_value vd)

(* Print a class type *)

let method_type priv ty =
  match priv, get_desc ty with
  | Mpublic, Tpoly(ty, tyl) -> (ty, tyl)
  | _ , _ -> (ty, [])

let prepare_method _lab (priv, _virt, ty) =
  let ty, _ = method_type priv ty in
  prepare_type ty

let tree_of_method mode (lab, priv, virt, ty) =
  let (ty, tyl) = method_type priv ty in
  let tty = tree_of_typexp ~base:With_locality.Const.legacy mode ty in
  let tyl = List.map Transient_expr.repr tyl in
  let qtvs = tree_of_univars tyl in
  let qtvs = zap_qtvs_if_boring qtvs in
  Variable_names.remove_names tyl;
  let priv = priv <> Mpublic in
  let virt = virt = Virtual in
  Ocsg_method (lab, priv, virt, Otyp_poly(qtvs, tty))

let rec prepare_class_type params = function
  | Cty_constr (_p, tyl, cty) ->
      let row = Btype.self_type_row cty in
      if List.memq (proxy row) !Aliases.visited_objects
      || not (List.for_all is_Tvar params)
      || deep_occur_list row tyl
      then prepare_class_type params cty
      else List.iter prepare_type tyl
  | Cty_signature sign ->
      (* Self may have a name *)
      let px = proxy sign.csig_self_row in
      if List.memq px !Aliases.visited_objects then Aliases.add_proxy px
      else Aliases.(visited_objects := px :: !visited_objects);
      Vars.iter (fun _ (_, _, ty) -> prepare_type ty) sign.csig_vars;
      Meths.iter prepare_method sign.csig_meths
  | Cty_arrow (_, ty, cty) ->
      prepare_type ty;
      prepare_class_type params cty

let rec tree_of_class_type mode params =
  function
  | Cty_constr (p', tyl, cty) ->
      let row = Btype.self_type_row cty in
      if List.memq (proxy row) !Aliases.visited_objects
      || not (List.for_all is_Tvar params)
      then
        tree_of_class_type mode params cty
      else
        let namespace = Namespace.best_class_namespace p' in
        Octy_constr (tree_of_path namespace p', tree_of_typlist Type_scheme tyl)
  | Cty_signature sign ->
      let px = proxy sign.csig_self_row in
      let self_ty =
        if Aliases.is_aliased_proxy px then
          Some
            (Otyp_var (false, Variable_names.(name_of_type new_name) px))
        else None
      in
      let csil = [] in
      let csil =
        List.fold_left
          (fun csil (ty1, ty2) -> Ocsg_constraint (ty1, ty2) :: csil)
          csil (tree_of_constraints params)
      in
      let all_vars =
        Vars.fold (fun l (m, v, t) all -> (l, m, v, t) :: all) sign.csig_vars []
      in
      (* Consequence of PR#3607: order of Map.fold has changed! *)
      let all_vars = List.rev all_vars in
      let csil =
        List.fold_left
          (fun csil (l, m, v, t) ->
            Ocsg_value
              (l, m = Asttypes.Mutable, v = Virtual,
               tree_of_typexp ~base:With_locality.Const.legacy mode t)
            :: csil)
          csil all_vars
      in
      let all_meths =
        Meths.fold
          (fun l (p, v, t) all -> (l, p, v, t) :: all)
          sign.csig_meths []
      in
      let all_meths = List.rev all_meths in
      let csil =
        List.fold_left
          (fun csil meth -> tree_of_method mode meth :: csil)
          csil all_meths
      in
      Octy_signature (self_ty, List.rev csil)
  | Cty_arrow (l, ty, cty) ->
      let lab =
        if !print_labels || is_omittable l then outcome_label l
        else Nolabel
      in
      let tr =
       if is_optional l then
         match get_desc (Ctype.expand_head !printing_env ty) with
         | Tconstr(path, [ty], _) when Path.same path Predef.path_option ->
             tree_of_typexp ~base:With_locality.Const.legacy mode ty
         | _ -> Otyp_stuff "<hidden>"
       else tree_of_typexp ~base:With_locality.Const.legacy mode ty in
      Octy_arrow (lab, tr, tree_of_class_type mode params cty)


let tree_of_class_param param variance =
  let ot_variance =
    if is_Tvar param then Asttypes.(NoVariance, NoInjectivity) else variance in
  (* CR layouts: fix next line when adding support for jkind
     annotations on class type parameters *)
  let ot_jkind = param_jkind param in
  match tree_of_typexp ~base:With_locality.Const.legacy Type_scheme param with
  | Otyp_var (ot_non_gen, ot_name) ->
      {ot_non_gen; ot_name; ot_variance = fst ot_variance;
       ot_injectivity = snd ot_variance; ot_rec = false; ot_jkind}
  | _ ->
      {ot_non_gen=false; ot_name="?"; ot_variance = fst ot_variance;
       ot_injectivity = snd ot_variance; ot_rec = false; ot_jkind}

let class_variance =
  let open Variance in let open Asttypes in
  List.map (fun v ->
    let inj = !Clflags.print_variance && Variance.mem Inj v in
    (match mem May_pos v, mem May_neg v with
    | false, false -> Bivariant
    | true, false -> Covariant
    | false, true -> Contravariant
    | true, true -> NoVariance),
    (if inj then Injective else NoInjectivity))

let tree_of_class_declaration id cl rs =
  let params = filter_params cl.cty_params in

  reset_except_conflicts ();
  List.iter Aliases.add params;
  prepare_class_type params cl.cty_type;
  let px = proxy (Btype.self_type_row cl.cty_type) in
  List.iter prepare_type params;

  List.iter (Aliases.add_printed ~non_gen:false) params;
  if Aliases.is_aliased_proxy px then
    Aliases.add_printed_proxy ~non_gen:false px;

  let vir_flag = cl.cty_new = None in
  Osig_class
    (vir_flag, Ident.name id,
     List.map2 tree_of_class_param params (class_variance cl.cty_variance),
     tree_of_class_type Type_scheme params cl.cty_type,
     tree_of_rec rs)

let tree_of_cltype_declaration id cl rs =
  let params = cl.clty_params in

  reset_except_conflicts ();
  List.iter Aliases.add params;
  prepare_class_type params cl.clty_type;
  let px = proxy (Btype.self_type_row cl.clty_type) in
  List.iter prepare_type params;

  List.iter (Aliases.add_printed ~non_gen:false) params;
  Aliases.mark_as_printed px;

  let sign = Btype.signature_of_class_type cl.clty_type in
  let has_virtual_vars =
    Vars.fold (fun _ (_,vr,_) b -> vr = Virtual || b)
      sign.csig_vars false
  in
  let has_virtual_meths =
    Meths.fold (fun _ (_,vr,_) b -> vr = Virtual || b)
      sign.csig_meths false
  in
  Osig_class_type
    (has_virtual_vars || has_virtual_meths, Ident.name id,
     List.map2 tree_of_class_param params (class_variance cl.clty_variance),
     tree_of_class_type Type_scheme params cl.clty_type,
     tree_of_rec rs)

(* Clauses of laws *)
let rec tree_of_spec ~bound (e : Spec.expression) : out_spec =
  match e with
  | Spec.Sexp_var id -> Ospec_var (Ident.name id)
  | Spec.Sexp_global (Pdot (Pident id, name))
  | Spec.Sexp_primitive (Pdot (Pident id, name))
    when Ident.same id ident_stdlib && String.Set.mem name bound ->
      (* Shortening [Stdlib.name] would capture the law parameter [name]. *)
      Ospec_global (Oide_dot (tree_of_path (Some Module) (Pident id), name))
  | Spec.Sexp_global path | Spec.Sexp_primitive path ->
      Ospec_global (tree_of_path (Some Value) path)
  | Spec.Sexp_constant (Spec.Const_int n) -> Ospec_constant (Oval_int n)
  | Spec.Sexp_apply (funct, args) ->
      let tree = tree_of_spec ~bound in
      let arg (lbl, e) = (label_of_spec lbl, tree e) in
      Ospec_apply (tree funct, List.map arg args)

and label_of_spec : Spec.arg_label -> Outcometree.arg_label = function
  | Spec.Nolabel -> Nolabel
  | Spec.Labelled s -> Labelled s

(* A type variable whose kind is not the default [value] is annotated with its
   kind at its first occurrence in the parameters: [(x : ('a : k)) (y : 'a)]. *)
let annotate_first_occurrences kinds params =
  let pending = ref kinds in
  let rec annotate (ty : out_type) : out_type =
    match ty with
    | Otyp_var (_, name) ->
        begin match List.assoc_opt name !pending with
        | Some kind ->
            pending := List.remove_assoc name !pending;
            Otyp_jkind_annot (ty, kind)
        | None -> ty
        end
    | Otyp_constr (p, args) -> Otyp_constr (p, List.map annotate args)
    | Otyp_arrow (label, modes, arg, ret) ->
        let arg = annotate arg in
        let ret = annotate ret in
        Otyp_arrow (label, modes, arg, ret)
    | Otyp_ret (modes, ty) -> Otyp_ret (modes, annotate ty)
    | Otyp_tuple tys -> Otyp_tuple (List.map labelled tys)
    | Otyp_unboxed_tuple tys -> Otyp_unboxed_tuple (List.map labelled tys)
    | Otyp_alias { non_gen; aliased; alias } ->
        Otyp_alias { non_gen; aliased = annotate aliased; alias }
    | Otyp_poly (vars, ty) -> Otyp_poly (vars, annotate ty)
    | Otyp_variant (Ovar_fields fields, closed, tags) ->
        let field (tag, empty, tys) = (tag, empty, List.map annotate tys) in
        Otyp_variant (Ovar_fields (List.map field fields), closed, tags)
    | Otyp_variant (Ovar_typ ty, closed, tags) ->
        Otyp_variant (Ovar_typ (annotate ty), closed, tags)
    | Otyp_object { fields; open_row } ->
        Otyp_object { fields = List.map labelled fields; open_row }
    | Otyp_class (p, args) -> Otyp_class (p, List.map annotate args)
    | Otyp_module { opack_path; opack_cstrs } ->
        Otyp_module { opack_path; opack_cstrs = List.map labelled opack_cstrs }
    | Otyp_mod (ty, modalities) -> Otyp_mod (annotate ty, modalities)
    | Otyp_attribute (ty, attr) -> Otyp_attribute (annotate ty, attr)
    | Otyp_abstract | Otyp_open | Otyp_manifest _ | Otyp_record _
    | Otyp_record_unboxed_product _ | Otyp_stuff _ | Otyp_sum _ | Otyp_quote _
    | Otyp_splice _ | Otyp_repr _ | Otyp_newlayout _ | Otyp_jkind_annot _
    | Otyp_of_kind _ ->
        ty
  and labelled : 'l. 'l * out_type -> 'l * out_type =
    fun (label, ty) -> (label, annotate ty)
  in
  List.map (fun (x, ty) -> (x, annotate ty)) params

let tree_of_jkind env jkind =
  out_jkind_option_of_jkind ~ignore_null:false env jkind

let tree_of_law_params params =
  let tys = List.map snd params in
  let base = With_locality.Const.legacy in
  prepare_for_printing tys;
  let params =
    List.map
      (fun (x, ty) -> (Ident.name x, tree_of_typexp ~base Type_scheme ty))
      params
  in
  let non_default_kinds =
    List.filter_map
      (fun (name, kind) -> Option.map (fun kind -> (name, kind)) kind)
      (zap_qtvs_if_boring (tree_of_qtvs (extract_qtvs tys)))
  in
  annotate_first_occurrences non_default_kinds params

let tree_of_law_clause decl =
  let bound =
    List.fold_left
      (fun bound (x, _) -> String.Set.add (Ident.name x) bound)
      String.Set.empty decl.law_params
  in
  tree_of_spec ~bound

let tree_of_law_declaration id decl =
  let olaw_params = tree_of_law_params decl.law_params in
  let tree = tree_of_law_clause decl in
  Osig_law
    { olaw_name = Ident.name id;
      olaw_params;
      olaw_assumptions = List.map tree decl.law_assumptions;
      olaw_conclusion = tree decl.law_conclusion }

let tree_of_jkind_declaration id decl =
  let ojkind =
    { ojkind_name = Ident.name id
    ; ojkind_jkind =
        Option.map
          (fun jkind ->
             jkind |> Jkind.Desc.of_const |> out_jkind_of_desc !printing_env)
          decl.jkind_manifest
    }
  in
  Osig_jkind ojkind

(* Print a module type *)

let wrap_env fenv ftree arg =
  (* We save the current value of the short-path cache *)
  (* From keys *)
  let env = !printing_env in
  let old_pers = !printing_pers in
  (* to data *)
  let old_map = !printing_map in
  let old_depth = !printing_depth in
  let old_cont = !printing_cont in
  set_printing_env (fenv env);
  let tree = ftree arg in
  if !Clflags.real_paths
     || same_printing_env env then ()
   (* our cached key is still live in the cache, and we want to keep all
      progress made on the computation of the [printing_map] *)
  else begin
    (* we restore the snapshotted cache before calling set_printing_env *)
    printing_old := env;
    printing_pers := old_pers;
    printing_depth := old_depth;
    printing_cont := old_cont;
    printing_map := old_map
  end;
  set_printing_env env;
  tree

let dummy =
  {
    type_params = [];
    type_arity = 0;
    type_kind = Type_abstract Definition;
    type_jkind = Jkind.Builtin.any ~why:Dummy_jkind;
    type_ikind = Types.ikinds_todo "print dummy";
    type_private = Public;
    type_manifest = None;
    type_variance = [];
    type_separability = [];
    type_is_newtype = false;
    type_expansion_scope = Btype.lowest_level;
    type_loc = Location.none;
    type_attributes = [];
    type_unboxed_default = false;
    type_uid = Uid.internal_not_actually_unique;
    type_unboxed_version = None;
  }

(** we hide items being defined from short-path to avoid shortening
    [type t = Path.To.t] into [type t = t].
*)

let ident_sigitem = function
  | Types.Sig_type(ident,_,_,_) ->  {hide=true;ident}
  | Types.Sig_jkind (ident,_,_)
  | Types.Sig_law (ident,_,_)
  | Types.Sig_class(ident,_,_,_)
  | Types.Sig_class_type (ident,_,_,_)
  | Types.Sig_module(ident,_, _,_,_,_)
  | Types.Sig_value (ident,_,_)
  | Types.Sig_modtype (ident,_,_)
  | Types.Sig_typext (ident,_,_,_)   ->  {hide=false; ident }

let hide ids env =
  let hide_id id env =
    (* Global idents cannot be renamed *)
    if id.hide && not (Ident.is_global_or_predef id.ident) then
      Env.add_type ~check:false (Ident.rename id.ident) dummy env
    else env
  in
  List.fold_right hide_id ids env

let with_hidden_items ids f =
  let with_hidden_in_printing_env ids f =
    wrap_env (hide ids) (Ident_names.with_hidden ids) f
  in
  if not !Clflags.real_paths then
    with_hidden_in_printing_env ids f
  else
    Ident_names.with_hidden ids f


let add_sigitem env x =
  Env.add_signature (Signature_group.flatten x) env

let expand_module_type =
  ref ((fun _env _mty -> assert false) :
      Env.t -> module_type -> module_type)

(** How to abbreviate signatures *)
module Abbrev = struct
  (* The code is substantially simpler if [width] is mutable. Strictly
     speaking, [depth] doesn't have to be mutable here but mixed mutability
     would be quite confusing. *)
  type t =
    { (* To what depth to unfold the module tree *)
      mutable depth : int
      (* How many signature items to print in total across all signatures *)
    ; mutable width : int
    }

  (** Standard abbreviation heuristic *)
  let abbrev () =
    { depth = 4
    ; width = 16
    }

  (** Don't print any signature items *)
  let ellipsis () =
    { depth = 0
    ; width =  0
    }

  (** Should we print anything in this signature *)
  let exhausted = function
    | Some {depth; width} -> depth <= 0 || width <= 0
    | None -> false

  (** Run [f] at one deeper unfolding level *)
  let deeper t f =
    match t with
    | Some t ->
        let saved = t.depth in
        t.depth <- t.depth - 1;
        let x = f () in
        t.depth <- saved;
        x
    | None -> f ()

  (** Reduce the remaining width by the number of items in [sg] and return
      the number of items to print in [sg] and a flag that inidicates whether
      [sg] is being trimmed. *)
  let items t sg =
    match t with
    | Some t ->
        let n = List.length sg in
        let k = min t.width n in
        t.width <- t.width - n;
        Some k, (k < n)
    | None ->
        None, false
end

let rec tree_of_modtype ?abbrev = function
  | Mty_ident p ->
      Omty_ident (tree_of_path (Some Module_type) p)
  | Mty_signature sg ->
      Omty_signature (tree_of_signature ?abbrev sg)
  | Mty_functor(param, ty_res, m_res, _st) ->
    (* [_st]aticity is printed as part of mode annotations on [param] *)
      wrap_mutation (fun () ->
      let param, env =
        tree_of_functor_parameter ?abbrev param
      in
      let res = wrap_env env (tree_of_modtype ?abbrev) ty_res in
      let mres =
        m_res
        |> With_locality.zap_to_legacy_exn ~arg:false
        |> tree_of_modes_const
      in
      Omty_functor (param, res, mres))
  | Mty_alias p ->
      Omty_alias (tree_of_path (Some Module) p)
  | Mty_strengthen _ as mty ->
      begin match !expand_module_type !printing_env mty with
      | Mty_strengthen (mty,p,a) ->
          let unaliasable =
            not (Aliasability.is_aliasable a)
            && not (Env.is_functor_arg p !printing_env)
          in
          Omty_strengthen
            (tree_of_modtype ?abbrev mty,
             tree_of_path (Some Module) p,
             unaliasable)
      | mty -> tree_of_modtype ?abbrev mty
      end

and tree_of_functor_parameter ?abbrev = function
  | Unit ->
      None, fun k -> k
  | Named (param, ty_arg, m_arg) ->
      let name, env =
        match param with
        | None -> None, fun env -> env
        | Some id ->
            Some (Ident.name id),
            fun k -> Env.add_module ~arg:true id Mp_present ty_arg k
      in
      let marg =
        m_arg
        |> With_locality.zap_to_legacy_exn ~arg:true
        |> tree_of_modes_const
      in
      Some (name, tree_of_modtype ?abbrev ty_arg, marg), env

and tree_of_signature ?abbrev = function
  | [] -> []
  | _ when Abbrev.exhausted abbrev -> [Osig_ellipsis]
  | sg ->
    Abbrev.deeper abbrev (fun () ->
      wrap_env (fun env -> env)(fun sg ->
        (* Only expand signatures to 'abbrev.depth' depth and print at most
           'abbrev.width' items overall. We just keep decreasing 'abbrev.width'
           during the traversal but make sure that we expand the current
           signature up to 'abbrev.width' before expanding it's components.
           Below, 'max_items' is the number of items we should print in the
           current signature and 'abbrev.width' is then be the remaining number
           of items. This is simpler to implement than proper breadth-first. *)
        let max_items, trimmed = Abbrev.items abbrev sg in
        let tree_groups =
          tree_of_signature_rec ?abbrev ?max_items !printing_env sg
        in
        let items =
          List.concat_map (fun (_env,l) -> List.map snd l) tree_groups
        in
        if trimmed then items @ [Osig_ellipsis] else items
        ) sg
    )

and tree_of_signature_rec ?abbrev ?max_items env' sg =
  let structured = List.of_seq (Signature_group.seq sg) in
  (* Don't descent into more than 'max_items' (if set) elements to save time. *)
  let collect_trees_of_rec_group max_items group =
    match max_items with
    | Some n when n <= 0 -> (max_items, (!printing_env, []))
    | Some _ | None ->
        let env = !printing_env in
        let env', group_trees =
          Ident_names.with_ctx
            (fun () -> trees_of_recursive_sigitem_group ?abbrev env group)
        in
        set_printing_env env';
        let max_items, group_trees = match max_items with
          | None -> None, group_trees
          | Some n ->
              let rec take n acc xs =
                match n, xs with
                | 0, _ | _, [] -> n, List.rev acc
                | n, x :: xs -> take (n-1) (x :: acc) xs
              in
              let n, group_trees = take n [] group_trees in
              Some n, group_trees
        in
        max_items, (env, group_trees)
  in
  set_printing_env env';
  snd (List.fold_left_map collect_trees_of_rec_group max_items structured)

and trees_of_recursive_sigitem_group ?abbrev env
    (syntactic_group: Signature_group.rec_group) =
  let display (x:Signature_group.sig_item) =
    x.src, tree_of_sigitem ?abbrev x.src
  in
  let env = Env.add_signature syntactic_group.pre_ghosts env in
  match syntactic_group.group with
  | Not_rec x -> add_sigitem env x, [display x]
  | Rec_group items ->
      let ids = List.map (fun x -> ident_sigitem x.Signature_group.src) items in
      List.fold_left add_sigitem env items,
      with_hidden_items ids (fun () -> List.map display items)

and tree_of_sigitem ?abbrev = function
  | Sig_value(id, decl, _) ->
      tree_of_value_description id decl
  | Sig_type(id, decl, rs, _) ->
      tree_of_type_declaration id decl rs
  | Sig_typext(id, ext, es, _) ->
      tree_of_extension_constructor id ext es
  | Sig_module(id, _, md, rs, _, ment) ->
      let abbrev =
        if List.exists (function
            | Parsetree.{attr_name = {txt="..."}; attr_payload = PStr []} ->
              true
            | _ -> false)
            md.md_attributes
          then Some (Abbrev.ellipsis ())
          else abbrev
      in
      tree_of_module ?abbrev ~ment id md rs
  | Sig_modtype(id, decl, _) ->
      tree_of_modtype_declaration ?abbrev id decl
  | Sig_class(id, decl, rs, _) ->
      tree_of_class_declaration id decl rs
  | Sig_class_type(id, decl, rs, _) ->
      tree_of_cltype_declaration id decl rs
  | Sig_jkind(id, decl, _) ->
      tree_of_jkind_declaration id decl
  | Sig_law(id, decl, _) ->
      tree_of_law_declaration id decl

and tree_of_modtype_declaration ?abbrev id decl =
  let mty =
    match decl.mtd_type with
    | None -> Omty_abstract
    | Some mty -> tree_of_modtype ?abbrev mty
  in
  Osig_modtype (Ident.name id, mty)

and tree_of_module ?abbrev ~ment id md rs = wrap_mutation (fun () ->
  let moda =
    if Mode.Modality.is_undefined md.md_modalities then
      Mode.Modality.Const.id
    else
      Ctype.zap_modalities_to_floor_if_at_least Alpha md.md_modalities
  in
  (* CR-someday zqian: unmentionable items of the other kinds should be
     bracketed as well. Also, the bracketed form is not valid syntax, so a
     signature with unmentionable items cannot be written as source. *)
  let name =
    match ment with
    | Unmentionable -> "[" ^ Ident.name id ^ "]"
    | Mentionable -> Ident.name id
  in
    Osig_module (name, tree_of_modtype ?abbrev md.md_type,
    tree_of_modalities Immutable moda,
    tree_of_rec rs)
  )

(* For the toplevel: merge with tree_of_signature? *)
let print_items showval env x =
  Variable_names.refresh_weak();
  Ident_conflicts.reset ();
  let extend_val env (sigitem,outcome) = outcome, showval env sigitem in
  let post_process (env,l) = List.map (extend_val env) l in
  List.concat_map post_process @@ tree_of_signature_rec env x

let same_path t t' =
  let open Types in
  eq_type t t' ||
  match get_desc t, get_desc t' with
    Tconstr(p,tl,_), Tconstr(p',tl',_) ->
      let (p1, s1) = best_type_path p and (p2, s2)  = best_type_path p' in
      begin match s1, s2 with
        Nth n1, Nth n2 when n1 = n2 -> true
      | (Id | Map _), (Id | Map _) when Path.same p1 p2 ->
          let tl = apply_subst s1 tl and tl' = apply_subst s2 tl' in
          List.length tl = List.length tl' &&
          List.for_all2 eq_type tl tl'
      | _ -> false
      end
  | _ ->
      false

type 'a diff = Same of 'a | Diff of 'a * 'a

let trees_of_type_expansion'
      ?spine ?(quantify = false) ~var_jkinds mode
      Errortrace.{ty = t; expanded = t'} =
  let tree_of_typexp' ?spine ty =
    let annot_var out =
      if var_jkinds then
        match get_desc ty with
        | Tvar { jkind; _ } | Tunivar { jkind; _ } ->
            let okind = out_jkind_of_desc !printing_env (Jkind.get jkind) in
            Otyp_jkind_annot (out, okind)
        | _ ->
            out
      else
        out
    in
    match if quantify then extract_qtvs [ty] else [] with
    | [] ->
        annot_var
          (tree_of_typexp ?spine ~base:With_locality.Const.legacy mode ty)
    | qtvs ->
        let rec add_layout acc (l : Jkind.Sort.Flat.t Jkind_types.Layout.t) =
          match l with
          | Sort (Genvar v, _) ->
              let id = (Jkind.Sort.Var.get_id v :> int) in
              if List.exists (fun v' ->
                   Int.equal id (Jkind.Sort.Var.get_id v' :> int)) acc
              then acc
              else v :: acc
          | Product ls -> List.fold_left add_layout acc ls
          | Addressable l | Box (l, _) -> add_layout acc l
          | Any _ | Sort ((Var _ | Univar _ | Base _), _) -> acc
        in
        let lpoly =
          List.fold_left (fun acc (_, jkind) ->
            match (Jkind.get jkind).base with
            | Layout l -> add_layout acc l
            | Kconstr _ -> acc) [] qtvs
          |> List.rev
        in
        Jkind_types.Sort.print_with_genvars lpoly (fun qsvs ->
          let out =
            tree_of_typexp ?spine ~base:With_locality.Const.legacy mode ty
          in
          let out =
            match zap_qtvs_if_boring (tree_of_qtvs qtvs) with
            | [] -> annot_var out
            | qtvs -> Otyp_poly (qtvs, out)
          in
          match qsvs with
          | [] -> out
          | _ -> Otyp_newlayout (qsvs, out))
  in
  Aliases.reset ();
  Aliases.mark_loops ?spine t;
  if same_path t t'
  then begin Aliases.add_delayed (proxy t); Same (tree_of_typexp' ?spine t) end
  else begin
    Aliases.mark_loops ?spine t';
    let spine', t' =
      if proxy t == proxy t' then
        let t'' = unalias t' in
        let spine' =
          Option.map (fun s ->
            match find_spine s t' with
            | None -> s
            | Some allowed ->
                TransientTypeMap.add (Transient_expr.repr t'') allowed s)
            spine
        in
        spine', t''
      else spine, t'
    in
    (* beware order matter due to side effect,
       e.g. when printing object types *)
    let first =
      (* preserve unreduced abbrevs in types *)
      with_reduced_abbrevs false (fun () -> tree_of_typexp' ?spine t)
    in
    let second = tree_of_typexp' ?spine:spine' t' in
    if first = second then Same first
    else Diff(first,second)
  end

let trees_of_type_expansion ?spine mode ty_exp =
  trees_of_type_expansion' ?spine ?quantify:None ~var_jkinds:false mode ty_exp

let pp_type ppf t =
  Style.as_inline_code !Oprint.out_type ppf t

let pp_type_expansion ppf = function
  | Same t -> pp_type ppf t
  | Diff(t,t') ->
      fprintf ppf "@[<2>%a@ =@ %a@]"
        pp_type t
        pp_type t'

(* Hide variant name and var, to force printing the expanded type *)
let hide_variant_name t =
  let open Types in
  match get_desc t with
  | Tvariant row ->
      let Row {fields; more; name; fixed; closed} = row_repr row in
      if name = None then t else
      Btype.newty2 ~level:(get_level t)
        (Tvariant
           (create_row ~fields ~fixed ~closed ~name:None
              ~more:(Ctype.newvar2 (get_level more)
                      (Jkind.Builtin.value ~why:Row_variable))))
  | _ -> t

let prepare_expansion ?spine Errortrace.{ty; expanded} =
  let expanded = hide_variant_name expanded in
  Variable_names.reserve ?spine ty;
  if not (same_path ty expanded) then
    Variable_names.reserve ?spine expanded;
  Errortrace.{ty; expanded}

(* Adapt functions to exposed interface *)
let abbreviate ~abbrev f =
  f ?abbrev:(if abbrev then Some (Abbrev.abbrev ()) else None)

(* let tree_of_path = tree_of_path None *)
let tree_of_typexp ~base mode ty = tree_of_typexp ~base mode ty
let tree_of_module ident ?(ellipsis = false) =
  tree_of_module ~ment:Mentionable ident
    ?abbrev:(if ellipsis then Some (Abbrev.ellipsis ()) else None)
let tree_of_signature sg = tree_of_signature sg
let tree_of_modtype ?(abbrev = false) ty =
  abbreviate ~abbrev tree_of_modtype ty
let namespaced_tree_of_path n = tree_of_path (Some n)
let tree_of_path p = tree_of_path None p
let tree_of_type_declaration ident td rs =
  with_hidden_items [{hide=true; ident}]
    (fun () -> tree_of_type_declaration ident td rs)
let tree_of_modtype_declaration ?(abbrev = false) id md =
  abbreviate ~abbrev tree_of_modtype_declaration id md

let best_type_path p =
  if !printing_env == Env.empty
  then (p, Id)
  else if !Clflags.real_paths
  then (p, Id)
  else
    let (p', s) = normalize_type_path !printing_env p in
    let get_path () =
      try
        get_best_path (Path.Map.find p' !printing_map) !printing_env
      with Not_found -> rewrite_double_underscore_paths !printing_env p'
    in
    while !printing_cont <> [] &&
      fst (path_size (get_path ()) !printing_env) > !printing_depth
    do
      printing_cont := List.map snd (Env.run_iter_cont !printing_cont);
      incr printing_depth;
    done;
    let p'' = get_path () in
    (* Format.eprintf "%a = %a -> %a@." path p path p' path p''; *)
    (p'', s)

let tree_of_class_type kind cty = tree_of_class_type kind [] cty
let prepare_class_type cty = prepare_class_type [] cty

let tree_of_type_path p =
  let (p', s) = best_type_path p in
  let p'' = if (s = Id) then p' else p in
  tree_of_path p''
