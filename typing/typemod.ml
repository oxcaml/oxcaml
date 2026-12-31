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

open Misc
open Longident
open Path
open Asttypes
open Parsetree
open Types
open Mode
open Format_doc

module Style = Misc.Style

let () = Includemod_errorprinter.register ()

module Sig_component_kind = Shape.Sig_component_kind
module String = Misc.Stdlib.String

type hiding_error =
  | Illegal_shadowing of {
      shadowed_item_id: Ident.t;
      shadowed_item_kind: Sig_component_kind.t;
      shadowed_item_loc: Location.t;
      shadower_id: Ident.t;
      user_id: Ident.t;
      user_kind: Sig_component_kind.t;
      user_loc: Location.t;
    }
  | Appears_in_signature of {
      opened_item_id: Ident.t;
      opened_item_kind: Sig_component_kind.t;
      user_id: Ident.t;
      user_kind: Sig_component_kind.t;
      user_loc: Location.t;
    }

type functor_dependency_error =
    Functor_applied
  | Functor_included

type impure_functor_body_reason =
  | Impure_binding
  | Generative_extension_constructor
  | Generative_functor_application
  | Impure_unpack
  | Impure_class
  | Stateless_ok

type error =
    Cannot_apply of module_type
  | Not_included of Includemod.explanation
  | Not_included_functor of Includemod.explanation
  | Cannot_eliminate_dependency of functor_dependency_error * module_type
  | Signature_expected
  | Structure_expected of module_type
  | Functor_expected of module_type
  | Signature_parameter_expected of module_type
  | Signature_result_expected of module_type
  | Recursive_include_functor
  | With_no_component of Longident.t
  | With_mismatch of Longident.t * Includemod.explanation
  | With_makes_applicative_functor_ill_typed of
      Longident.t * Path.t * Includemod.explanation
  | With_changes_module_alias of Longident.t * Ident.t * Path.t
  | With_makes_impure_functor_argument of Longident.t * Path.t * Path.t
  | Modsubst_makes_impure_functor_argument of string * Path.t * Path.t
  | Impure_functor_applies_own_module of Path.t * string option
  | With_cannot_remove_constrained_type
  | With_package_manifest of Longident.t * type_expr
  | Repeated_name of Sig_component_kind.t * string
  | Non_generalizable of { vars : type_expr list; expression : type_expr }
  | Non_generalizable_module of
      { vars : type_expr list; item : value_description; mty : module_type }
  | Implementation_is_required of string
  | Interface_not_compiled of string
  | Pack_interface_is_static of string
  | Not_allowed_in_functor_body of Mtype.Contains_type_or_jkind.t
  | Not_includable_in_functor_body of Mtype.Contains_type_or_jkind.t
  | Impure_in_pure_functor of string
  | Not_a_packed_module of type_expr
  | Incomplete_packed_module of type_expr
  | Scoping_pack of Longident.t * type_expr
  | Recursive_module_require_explicit_type
  | Apply_generative
  | Cannot_scrape_alias of Path.t
  | Cannot_scrape_package_type of Path.t
  | Badly_formed_signature of string * Typedecl.error
  | Cannot_hide_id of hiding_error
  | Invalid_type_subst_rhs
  | Non_packable_local_modtype_subst of Path.t
  | With_cannot_remove_packed_modtype of Path.t * module_type
  | Cannot_alias of Path.t
  | Strengthening_mismatch of Longident.t * Includemod.explanation
  | Cannot_pack_parameter
  | Compiling_as_parameterised_parameter
  | Cannot_compile_implementation_as_parameter
  | Cannot_implement_parameter of Compilation_unit.Name.t * Misc.filepath
  | Argument_for_non_parameter of Global_module.Name.t * Misc.filepath
  | Cannot_find_argument_type of Global_module.Parameter_name.t
  | Inconsistent_argument_types of {
      new_arg_type : Global_module.Parameter_name.t option;
      old_arg_type : Global_module.Parameter_name.t option;
      old_source_file : Misc.filepath;
    }
  | Duplicate_parameter_name of Global_module.Parameter_name.t
  | Laws_not_supported
  | Unrepresentable_include of Env.unrepresentable_item
  | Unrepresentable_open of Env.unrepresentable_item
  | Unrepresentable_argument of
      Global_module.Parameter_name.t * Env.unrepresentable_item


exception Error_forward of Location.error
exception Errors of Location.t * Typing_recovery.Error_set.t

module Error : sig
  type exn += In_context of Location.t * Env.t * error

  val log_or_raise : Location.t -> Env.t -> error -> unit
  val log_and_raise : Location.t -> Env.t -> error -> 'a
end = struct
  type exn += In_context of Location.t * Env.t * error

  let log_and_raise loc env err =
    Typing_recovery.log_and_raise (In_context (loc, env, err))

  let log_or_raise loc env err =
    Typing_recovery.log_or_raise (In_context (loc, env, err))

  let () =
    Typing_recovery.register_recoverable (function
        | In_context _ | Error_forward _-> true
        | _ -> false
      )
end

let new_mode_var_from_annots (m : With_locality.Const.Option.t) =
  let mode = Mode.With_regionality.newvar 0 in
  let min =
    With_locality.Const.Option.value ~default:With_locality.Const.min m
  in
  let max =
    With_locality.Const.Option.value ~default:With_locality.Const.max m
  in
  With_regionality.submode_exn
    (min |> With_locality.of_const |> with_locality_as_regionality)
    mode;
  With_regionality.submode_exn
    mode
    (max |> With_locality.of_const |> with_locality_as_regionality);
  mode

let register_allocation loc : With_locality.lr * With_regionality.lr =
  let upper_bound =
    With_locality.of_const
      ~hint_comonadic:Module_allocated_on_heap
      { With_locality.Const.max with areality = Global }
  in
  let mode_with_locality, _ = With_locality.newvar_below 0 upper_bound in
  let closed_over_mode =
    with_locality_as_regionality
      ~allocation:({loc; txt = Unknown})
      mode_with_locality
  in
  mode_with_locality, closed_over_mode

open Typedtree

let rec path_concat head p =
  match p with
    Pident tail -> Pdot (Pident head, Ident.name tail)
  | Pdot (pre, s) -> Pdot (path_concat head pre, s)
  | Papply _ -> assert false
  | Pextra_ty (p, extra) -> Pextra_ty (path_concat head p, extra)

let location_of_structure sstr =
  sstr
  |> List.map (fun {pstr_loc; _} -> pstr_loc)
  |> function
  | [] -> Location.none
  | (_ :: _) as xs -> Location.merge xs

let apply_is_contained_by ~loc_md item ?modalities mode =
  let is_contained_by : Hint.is_contained_by =
    { containing = Structure (item, Modality);
      container = (loc_md, Structure) }
  in
  Ctype.apply_right_is_contained_by is_contained_by ?modalities mode

(** Given a value whose location in the source code is described by [pp] and at
[mode], infer the modalities on the value when it's placed as an [item] in a
structure. The structure is at [loc_md] and [md_mode] *)
let infer_modalities pp ~loc_md item ~md_mode ~mode =
    (* Values are packed into a structure at modes weaker than they actually
      are. This is to allow our legacy zapping behavior. For example:

      module M = struct
        let foo x = x
        let bar = use_portable foo
      end
      module type S = module type of M
      use_portable M.foo

      We want [bar] to access [foo] as portable. On the other hand, [S] will be
      allowed on both sides of inclusion check, so stronger isn't always better.
      For legacy compatibility, we will fix [S.foo] to be [nonportable], which
      should fix [M.foo] to be [nonportable] as well, in order to ensure all
      invocations of [module type of M] give the same module type.

      To achieve that, the mode of [foo] to be exposed as [M.foo] should be a
      flexible mode variable weaker than its actual mode.
    *)
    let mode, _ =
      Mode.With_regionality.newvar_above (Ctype.get_current_level ()) mode
    in
    (* Upon construction, for comonadic (prescriptive) axes, module
    must be weaker than the values therein, for otherwise operations
    would be allowed to performed on the module (and extended to the
    values) that's disallowed for the values.

    For monadic (descriptive) axes, the restriction is not on the
    construction but on the projection, which is modelled by the
    [Diff] modality in [mode.ml]. *)
    let mode' = md_mode |> apply_is_contained_by ~loc_md item in
    With_regionality.Comonadic.submode_err pp mode.comonadic mode'.comonadic;
    Mode.Modality.infer ~md_mode ~mode

(** For an [include M] clause where [M] is at [mode] and [loc], and an [item] in
[M] with [modalities] on it, calculate the modalities on the [item] to be used
in the enclosing structure which is at [md_mode] and [loc_md]. *)
let rebase_modalities ~loc ~loc_md item ~md_mode ~mode modalities =
  let pp : Hint.pinpoint = (loc, Structure_item item) in
  let is_contained_by : Hint.is_contained_by =
    { containing = Structure (item, Modality);
      container = (loc, Structure)}
  in
  let mode = Modality.apply_left ~is_contained_by modalities mode in
  infer_modalities pp ~loc_md item ~md_mode ~mode

(** Similiar to [rebase_modalities] but lifted to signatures. *)
let rebase_modalities_sg ~loc ~loc_md ~md_mode ~mode sg =
  List.map (function
    | Sig_value (id, vd, vis) ->
        let val_modalities =
          vd.val_modalities
          |> rebase_modalities ~loc ~loc_md (Value, id) ~md_mode ~mode
        in
        let vd = {vd with val_modalities} in
        Sig_value (id, vd, vis)
    | Sig_module (id, pres, md, rec_, vis, ment) ->
        let md_modalities =
          md.md_modalities
          |> rebase_modalities ~loc ~loc_md (Module, id) ~md_mode ~mode
        in
        let md = {md with md_modalities} in
        Sig_module (id, pres, md, rec_, vis, ment)
    | item -> item
    ) sg

(* Extract a signature from a module type *)

let extract_sig env loc mty =
  match Mtype.scrape_alias env mty with
    Mty_signature sg -> sg
  | Mty_alias path ->
      Error.log_and_raise loc env (Cannot_scrape_alias path)
  | _ -> Error.log_and_raise loc env Signature_expected

let extract_sig_open env loc mty =
  match Mtype.scrape_alias env mty with
    Mty_signature sg -> sg
  | Mty_alias path ->
      Error.log_and_raise loc env (Cannot_scrape_alias path)
  | mty -> Error.log_and_raise loc env (Structure_expected mty)

let resolve_value_sorts ~why ~error ~loc env sg =
  let sort_env = Env.add_signature sg env in
  List.map (fun item ->
    match
      Env.sort_of_signature_item ~why sort_env
        (Subst.Lazy.of_signature_item item),
      item
    with
    | Ok (Some sort),
      Sig_value (id, ({ val_kind = Val_reg Unrepresentable; _ } as vd), vis) ->
      Sig_value (id, { vd with val_kind = Val_reg (Representable sort) }, vis)
    | Ok _, _ -> item
    | Error unrep, _ -> Error.log_and_raise loc sort_env (error unrep))
    sg

(* [-pure-app-funct]: the bodies of applicative functors must be pure: if
   such a functor returns then the resulting module is always the same. Every
   expression whose result is bound must either be a pure value (see
   [Typecore.is_pure_value]) or be typed as [stateless], in which case the
   bound values are also required to be [stateless] and are made
   [immutable]. *)
let pure_functor_body ~funct_body =
  funct_body
  && !Clflags.pure_applicative_functors
  && !Clflags.applicative_functors

(* The innermost applicative functor whose body is being checked, for
   [-pure-app-funct-log]. *)
let current_functor = ref Location.none

(* The applicative functors found to have impure bodies. *)
let impure_functors : (Location.t, unit) Hashtbl.t = Hashtbl.create 16

let census_line line =
  Clflags.pure_applicative_functors_census :=
    line :: !Clflags.pure_applicative_functors_census

let log_line file ~kind ~detail loc =
  let pos : Lexing.position = loc.Location.loc_start in
  let fpos : Lexing.position = !current_functor.Location.loc_start in
  let line =
    Printf.sprintf "%s\t%s\t%s\t%d\t%d\t%b\t%s\t%s\t%s:%d:%d\n"
      (Sys.getcwd ()) !Location.input_name pos.pos_fname pos.pos_lnum
      (pos.pos_cnum - pos.pos_bol) loc.Location.loc_ghost kind detail
      fpos.pos_fname fpos.pos_lnum (fpos.pos_cnum - fpos.pos_bol)
  in
  if String.equal file "+cms" then census_line line
  else
    let oc =
      open_out_gen [Open_wronly; Open_append; Open_creat; Open_text] 0o666 file
    in
    Fun.protect ~finally:(fun () -> close_out oc) (fun () ->
      output_string oc line)

let log_impure_functor_body file ~detail loc reason =
  (match reason with
   | Stateless_ok -> ()
   | Impure_binding | Generative_extension_constructor
   | Generative_functor_application | Impure_unpack | Impure_class ->
       Hashtbl.replace impure_functors !current_functor ());
  let kind =
    match reason with
    | Impure_binding -> "binding"
    | Generative_extension_constructor -> "extension"
    | Generative_functor_application -> "generative-app"
    | Impure_unpack -> "unpack"
    | Impure_class -> "class"
    | Stateless_ok -> "stateless-ok"
  in
  log_line file ~kind ~detail loc

(* Log each checked applicative functor, so that pure ones are counted too. *)
let log_functor ~funct_body loc f =
  match !Clflags.pure_applicative_functors_log with
  | Some file when pure_functor_body ~funct_body ->
      let saved = !current_functor in
      current_functor := loc;
      log_line file ~kind:"functor" ~detail:"" loc;
      Misc.try_finally f ~always:(fun () -> current_functor := saved)
  | Some _ | None -> f ()

let rec functor_chain_locs modl =
  match modl.mod_desc with
  | Tmod_functor (_, body, _) -> modl.mod_loc :: functor_chain_locs body
  | Tmod_constraint (modl, _, _, _) -> functor_chain_locs modl
  | Tmod_ident _ | Tmod_structure _ | Tmod_apply _ | Tmod_apply_unit _
  | Tmod_unpack _ -> []

let uid_to_string uid = Format.asprintf "%a" Shape.Uid.print uid

(* With -pure-app-funct-log, record the uids of module bindings of functors
   whose bodies (or curried bodies) are impure. *)
let record_impure_functor_uid modl md_uid name loc =
  match !Clflags.pure_applicative_functors_log with
  | None -> ()
  | Some _ ->
      if List.exists (Hashtbl.mem impure_functors) (functor_chain_locs modl)
      then begin
        let uid = uid_to_string md_uid in
        Clflags.pure_applicative_functors_impure_uids :=
          uid :: !Clflags.pure_applicative_functors_impure_uids;
        let pos : Lexing.position = loc.Location.loc_start in
        census_line
          (Printf.sprintf "UID\t%s\timpl\t%s\t%s:%d\n" uid
             (Option.value name ~default:"_") pos.pos_fname pos.pos_lnum)
      end

(* -pure-app-funct-generative *)
let generative_uids =
  lazy (
    match !Clflags.pure_applicative_functors_generative with
    | None -> Hashtbl.create 1
    | Some file ->
        let tbl = Hashtbl.create 1024 in
        let ic = open_in file in
        Fun.protect ~finally:(fun () -> close_in ic) (fun () ->
          try
            while true do
              let line = String.trim (input_line ic) in
              if line <> "" then Hashtbl.replace tbl line ()
            done
          with End_of_file -> ());
        tbl)

(* When a unit fails to type-check with -pure-app-funct-generative, the
   compiler reruns itself with PURE_APP_FUNCT_RETRY set to
   "UID,...|RECORD": the listed functors are then not treated as generative,
   and RECORD is appended to the census in the .cms file. *)
let retry_spec =
  match Sys.getenv_opt "PURE_APP_FUNCT_RETRY" with
  | None -> None
  | Some s ->
      match String.index_opt s '|' with
      | None -> Some (s, "")
      | Some i ->
          Some (String.sub s 0 i, String.sub s (i + 1) (String.length s - i - 1))

let generative_excluded =
  match retry_spec with
  | None -> []
  | Some (excl, _) -> List.filter (fun s -> s <> "") (String.split_on_char ',' excl)

(* The uid of the declaration of the functor at [path]. *)
let functor_decl_uid path env =
  match Env.find_module_lazy (Env.normalize_module_path None env path) env with
  | md -> Some (uid_to_string md.Subst.Lazy.md_uid)
  | exception Not_found -> None

let generative_functor_uid path env =
  match !Clflags.pure_applicative_functors_generative with
  | None -> None
  | Some _ ->
      match functor_decl_uid path env with
      | Some uid ->
          if Sys.getenv_opt "PURE_APP_FUNCT_DEBUG" <> None then
            prerr_endline ("PAF-DEBUG " ^ Path.name path ^ " -> " ^ uid);
          if Hashtbl.mem (Lazy.force generative_uids) uid
             && not (List.mem uid generative_excluded)
          then Some uid
          else None
      | None -> None

(* -pure-app-funct-log also records, in the census:

   - APP <enclosing> <decl> <file:line:col> <ctx>: an application of the
     functor with declaration uid <decl>. <enclosing> is the impl uid (as in
     the UID ... impl lines) of the innermost applicative functor whose body
     contains the application, "?" if that functor is not bound by a module
     binding, or "-" if there is none. <ctx> is "str" for applications in the
     structure of the body, "expr" for applications inside expressions of the
     body (e.g. [let module], first-class modules), and "-".

   - Where to insert "()" to make functors generative, as
     <kind> <uids> <file> <byte offset> <how> <count>, where <uids> are the
     comma-separated uids of the functors with that location (several for
     ppx_template copies), <kind> is prefixed with "GHOST-" for ghost
     locations, and:
     . DEF <impl uids> ... paren-at <nparams>: a functor definition; the
       offset is that of the "(" of its last parameter, after whose matching
       ")" " ()" is to be inserted.
     . SIG <decl uids> ... paren-at <nparams>: likewise for a functor
       declaration, or
       SIG <decl uids> ... arrow <nparams>: a declaration whose last parameter
       is anonymous ([S -> T]); " -> functor ()" is to be inserted at the
       offset, the end of that parameter.
     . APPLY <decl uids> ... exact <nargs>: an application of the functor to
       <nargs> arguments; "()" is to be inserted at the offset, the end of
       the application. *)

let logging_functors () = Option.is_some !Clflags.pure_applicative_functors_log

(* The impl uids of the functors bound by module bindings, indexed by the
   location of each functor of their curried chain. *)
let functor_impl_uids : (Location.t, string) Hashtbl.t = Hashtbl.create 16

(* The applicative functor whose body is being typed, if any. Unlike
   [current_functor], this is also unset in the bodies of generative
   functors. *)
let app_enclosing : Location.t option ref = ref None

let with_app_enclosing ~funct_body loc f =
  if not (logging_functors ()) then f ()
  else begin
    let saved = !app_enclosing in
    app_enclosing :=
      if funct_body && !Clflags.applicative_functors then Some loc else None;
    Misc.try_finally f ~always:(fun () -> app_enclosing := saved)
  end

type app_entry =
  { app_enclosing : Location.t option;
    app_in_expr : bool;
    app_decl : string;
    app_loc : Location.t }

let app_entries : app_entry list ref = ref []

(* (kind, file, offset, how, count, uid), most recent first *)
let edit_entries = ref []

let add_edit kind ~ghost (pos : Lexing.position) ~how ~count uid =
  let kind = if ghost then "GHOST-" ^ kind else kind in
  edit_entries :=
    (kind, pos.pos_fname, pos.pos_cnum, how, count, uid) :: !edit_entries

let record_functor_impl_uid modl md_uid =
  if logging_functors () then begin
    let uid = uid_to_string md_uid in
    List.iter (fun loc -> Hashtbl.replace functor_impl_uids loc uid)
      (functor_chain_locs modl)
  end

(* A functor definition [module F (X : S) ... = ...] or
   [module F = functor (X : S) ... -> ...], possibly with constraints. *)
let rec log_functor_decl (smty : Parsetree.module_type) uid =
  let rec loop (smty : Parsetree.module_type) last n =
    match smty.pmty_desc with
    | Pmty_functor (Named (name, arg, modes), res, _) ->
        let point =
          if name.loc = Location.none then
            (* [S -> T] *)
            let end_ =
              List.fold_left
                (fun (e : Lexing.position) (m : _ Location.loc) ->
                   if m.loc.loc_end.pos_cnum > e.pos_cnum then m.loc.loc_end
                   else e)
                arg.pmty_loc.loc_end modes
            in
            arg.pmty_loc.loc_ghost, end_, "arrow"
          else smty.pmty_loc.loc_ghost, smty.pmty_loc.loc_start, "paren-at"
        in
        loop res (Some point) (n + 1)
    | Pmty_functor (Unit, _, _) -> None
    | _ -> Option.map (fun p -> p, n) last
  in
  match loop smty None 0 with
  | Some ((ghost, pos, how), count) -> add_edit "SIG" ~ghost pos ~how ~count uid
  | None -> ()

and log_functor_def (smod : Parsetree.module_expr) uid =
  let rec loop (smod : Parsetree.module_expr) last n =
    match smod.pmod_desc with
    | Pmod_functor (Named _, body) -> loop body (Some smod.pmod_loc) (n + 1)
    | Pmod_functor (Unit, _) -> None
    | Pmod_constraint (body, smty, _) when n = 0 ->
        (* [module F : functor (X : S) -> T = ...] *)
        Option.iter (fun smty -> log_functor_decl smty uid) smty;
        loop body last n
    | _ -> Option.map (fun l -> l, n) last
  in
  match loop smod None 0 with
  | Some (loc, count) ->
      add_edit "DEF" ~ghost:loc.Location.loc_ghost loc.loc_start ~how:"paren-at"
        ~count uid
  | None -> ()

let log_functor_def smod md_uid =
  if logging_functors () then log_functor_def smod (uid_to_string md_uid)

let log_functor_decl smty md_uid =
  if logging_functors () then log_functor_decl smty (uid_to_string md_uid)

(* An application [F(X)...(Y)] of [funct] to [nargs] arguments, all
   non-unit. *)
let log_application ~funct_body env (smod : Parsetree.module_expr) funct
    ~nargs =
  if logging_functors () then begin
    let rec strip m =
      match m.mod_desc with
      | Tmod_constraint (m, _, _, _) -> strip m
      | _ -> m
    in
    let decl =
      match (strip funct).mod_desc with
      | Tmod_ident (p, _) ->
          Option.value (functor_decl_uid p env) ~default:"?"
      | _ -> "?"
    in
    let loc = smod.pmod_loc in
    app_entries :=
      { app_enclosing = !app_enclosing; app_in_expr = not funct_body;
        app_decl = decl; app_loc = loc }
      :: !app_entries;
    add_edit "APPLY" ~ghost:loc.loc_ghost loc.loc_end ~how:"exact"
      ~count:nargs decl
  end

let flush_functor_log () =
  let seen = Hashtbl.create 16 in
  List.iter (fun e ->
      let enclosing, ctx =
        match e.app_enclosing with
        | None -> "-", "-"
        | Some l ->
            Option.value (Hashtbl.find_opt functor_impl_uids l) ~default:"?",
            if e.app_in_expr then "expr" else "str"
      in
      let pos = e.app_loc.loc_start in
      let line =
        Printf.sprintf "APP\t%s\t%s\t%s:%d:%d\t%s\n" enclosing e.app_decl
          pos.pos_fname pos.pos_lnum (pos.pos_cnum - pos.pos_bol) ctx
      in
      if not (Hashtbl.mem seen line) then begin
        Hashtbl.add seen line ();
        census_line line
      end)
    (List.rev !app_entries);
  app_entries := [];
  (* One line per location, with all the uids for that location. *)
  let groups = Hashtbl.create 16 in
  let order = ref [] in
  List.iter (fun (kind, file, off, how, count, uid) ->
      let key = kind, file, off, how, count in
      match Hashtbl.find_opt groups key with
      | None ->
          Hashtbl.add groups key (ref [uid]);
          order := key :: !order
      | Some uids -> if not (List.mem uid !uids) then uids := uid :: !uids)
    (List.rev !edit_entries);
  edit_entries := [];
  List.iter (fun ((kind, file, off, how, count) as key) ->
      let uids = List.rev !(Hashtbl.find groups key) in
      census_line
        (Printf.sprintf "%s\t%s\t%s\t%d\t%s\t%d\n" kind
           (String.concat "," uids) file off how count))
    (List.rev !order)

let () = Clflags.pure_applicative_functors_flush := flush_functor_log

(* The generative functors used in type paths (which is an error) and the
   generative applications made while typing this unit. *)
let generative_type_paths = ref []
let generative_uses = ref []
let typing_succeeded = ref false

let add_uid r uid = if not (List.mem uid !r) then r := uid :: !r

let () =
  Env.generative_functor_uid := (fun path env ->
    let res = generative_functor_uid path env in
    Option.iter (add_uid generative_type_paths) res;
    res)

let () =
  at_exit (fun () ->
    if not !typing_succeeded && !generative_uses <> [] then
      prerr_endline
        ("GENERATIVE-USES " ^ String.concat " " (List.rev !generative_uses)))

(* Mark the types that generative application made fresh, so that type
   errors in other units can be attributed to the functor. *)
let rec tag_generative_types env uid mty =
  match Mtype.scrape env mty with
  | Mty_signature sg ->
      let attr =
        { Parsetree.attr_name =
            Location.mknoloc (Env.generative_type_attr_prefix ^ uid);
          attr_payload = Parsetree.PStr [];
          attr_loc = Location.none }
      in
      Mty_signature (List.map (function
        | Sig_type (id, decl, rs, vis) when decl.type_manifest = None ->
            Sig_type (id,
              { decl with type_attributes = attr :: decl.type_attributes },
              rs, vis)
        | Sig_module (id, pres, md, rs, vis, ment) ->
            Sig_module (id, pres,
              { md with md_type = tag_generative_types env uid md.md_type },
              rs, vis, ment)
        | item -> item) sg)
  | mty -> mty

let rerun_compiler ~quiet ~stop_after_typing excluded record =
  let spec = String.concat "," excluded ^ "|" ^ record in
  let args = List.tl (Array.to_list Sys.argv) in
  let args =
    if not stop_after_typing then args
    else if List.mem "-stop-after" args then
      (* Only one -stop-after is allowed. *)
      let rec replace = function
        | "-stop-after" :: _ :: rest -> "-stop-after" :: "typing" :: replace rest
        | a :: rest -> a :: replace rest
        | [] -> []
      in
      replace args
    else args @ ["-stop-after"; "typing"]
  in
  let cmd =
    if quiet then
      Filename.quote_command Sys.executable_name args
        ~stdout:"/dev/null" ~stderr:"/dev/null"
    else Filename.quote_command Sys.executable_name args
  in
  flush_all ();
  Sys.command ("PURE_APP_FUNCT_RETRY=" ^ Filename.quote spec ^ " " ^ cmd)

(* Type a unit; if it fails and generative functors were involved, find a
   small set of them that must be applicative for it to type-check, and
   rerun the compiler with those functors applicative, recording them. *)
let with_generative_retry ~source f =
  begin match retry_spec with
  | Some (_, record) when record <> "" ->
      Clflags.pure_applicative_functors_census :=
        ("GENFAIL\t" ^ record ^ "\n") :: !Clflags.pure_applicative_functors_census
  | _ -> ()
  end;
  match f () with
  | result -> typing_succeeded := true; result
  | exception exn
    when retry_spec = None
         && Option.is_some !Clflags.pure_applicative_functors_generative ->
      let paths = List.rev !generative_type_paths in
      let uses =
        List.filter (fun u -> not (List.mem u paths)) (List.rev !generative_uses)
      in
      let ok excluded =
        rerun_compiler ~quiet:true ~stop_after_typing:true excluded "" = 0
      in
      let local_fix =
        if paths = [] && uses = [] then None
        else if paths <> [] && ok paths then Some ([], true)
        else if not (ok (paths @ uses)) then None
        else if List.length uses > 12 then Some (uses, false)
        else
          Some (List.fold_left (fun needed u ->
              let without = List.filter (fun v -> v <> u) needed in
              if ok (paths @ without) then without else needed)
            uses uses, true)
      in
      begin match local_fix with
      | Some (needed, minimized) ->
          let record =
            String.concat "\t"
              [ "type-path:" ^ String.concat " " paths;
                "needed-uses:" ^ String.concat " " needed;
                "all-uses:" ^ String.concat " " uses;
                "minimized:" ^ Bool.to_string minimized;
                source ]
          in
          let code =
            rerun_compiler ~quiet:false ~stop_after_typing:false (paths @ needed)
              record
          in
          if code = 127 then raise exn;
          typing_succeeded := true;
          exit code
      | None ->
          (* Blame the generatively-typed types (possibly from other units)
             that appear in the error, or failing that, that were looked up. *)
          let seen = Hashtbl.copy Env.generative_types_seen in
          Hashtbl.reset Env.generative_types_seen;
          begin match Location.error_of_exn exn with
          | Some (`Ok report) ->
              (try ignore (Format.asprintf "%a" Location.print_report report)
               with _ -> ())
          | _ -> ()
          end;
          let blamed, how =
            if Hashtbl.length Env.generative_types_seen > 0
            then Env.generative_types_seen, "in-error"
            else seen, "looked-up"
          in
          if Hashtbl.length blamed > 0 then
            prerr_endline
              ("GENERATIVE-BLAME " ^ how ^ " "
               ^ String.concat " "
                   (Hashtbl.fold (fun uid p acc -> (uid ^ "=" ^ p) :: acc)
                      blamed []));
          raise exn
      end


let impure_functor_body ?(detail = "") loc reason =
  match !Clflags.pure_applicative_functors_log with
  | Some file -> log_impure_functor_body file ~detail loc reason
  | None ->
  let what =
    match reason with
    | Impure_binding ->
        "This expression is neither a pure value nor stateless."
    | Generative_extension_constructor ->
        "This defines a fresh extension constructor."
    | Generative_functor_application ->
        "This applies a generative functor."
    | Impure_unpack ->
        "This unpacks an expression that is neither a pure value nor \
         stateless."
    | Impure_class ->
        "This class definition performs computation."
    | Stateless_ok -> "This expression is stateless."
  in
  Location.prerr_warning loc (Warnings.Impure_applicative_functor_body what)

let stateless_env loc env =
  Env.add_const_closure_lock ~ghost:true (loc, Expression)
    { Mode.With_regionality.Comonadic.Const.max with
      statefulness = Mode.Statefulness.Const.Stateless }
    env

(* Snapshot both type and mode changes, and the delayed checks registered
   while typing (e.g. for unused values), so that typing can be undone. *)
let snapshot_typing () =
  Btype.snapshot (), Typecore.snapshot_delayed_checks (),
  Shape.Uid.get_stamp ()

let backtrack_typing (snap, checks, stamp) =
  Btype.backtrack snap;
  Typecore.restore_delayed_checks checks;
  Shape.Uid.set_stamp stamp

(* Run [f] without reporting warnings (the same code has already been typed),
   undoing it and returning [None] if it fails. *)
let try_typing f =
  let snap = snapshot_typing () in
  match Warnings.without_warnings f with
  | x -> Some x
  | exception (Out_of_memory | Stack_overflow | Sys.Break as exn) -> raise exn
  | exception _ -> backtrack_typing snap; None

(* Type some code with [normal]. If [check] finds that the result is impure,
   check whether the code can instead be typed with [stateless]. That is
   first tried on top of the normal typing, so that in the common case where it
   fails the normal typing (with its warnings and delayed checks) is kept. *)
let type_pure_or_stateless ?(keep_normal = false) ~normal ~check ~stateless
    ~on_impure ~on_stateless () =
  let before_normal = snapshot_typing () in
  let res = normal () in
  match check res with
  | Ok () -> res
  | Error impure ->
      let after_normal = snapshot_typing () in
      let stateless_ok =
        match try_typing stateless with
        | Some _ -> backtrack_typing after_normal; true
        | None -> false
      in
      if not stateless_ok then begin on_impure impure; res end
      else if keep_normal then begin
        (* When only logging, keep the normal typing. *)
        on_stateless impure; res
      end
      else begin
        backtrack_typing before_normal;
        match try_typing stateless with
        | Some res -> res
        | None -> on_impure impure; normal ()
      end

(* Pure functors ([[@pure]]).

   A functor marked [[@pure]] must have a body without side effects: every
   binding is a pure value without side effects
   ([Typecore.is_strictly_pure_value]), or typechecks as [stateless] (as for
   [-pure-app-funct]); bindings that bind no variables and toplevel
   expressions must be pure values; and only pure functors are applied. An
   unmarked applicative functor is inferred to be pure if its body satisfies
   the same conditions without the [stateless] typing.

   A marker on a functor applies to the curried chain of functors that it
   starts, up to the first generative parameter. It can be written on a
   functor expression or type ([functor [@pure] (X : S) -> ...]), or on the
   module binding, declaration or module type declaration whose module
   (type) is a functor ([module F (X : S) = ... [@@pure]]). *)

let pure_attr_name = "pure"

let is_pure_attr a = Builtin_attributes.attr_equals_builtin a pure_attr_name

let synthetic_pure_attr =
  Ast_helper.Attr.mk (Location.mknoloc pure_attr_name) (Parsetree.PStr [])

(* Marks the attribute used for misplaced attribute warnings. *)
let has_pure_attr attrs = Builtin_attributes.has_attribute pure_attr_name attrs

let mark_mty_pure (smty : Parsetree.module_type) =
  match smty.pmty_desc with
  | Pmty_functor (Named _, _, _) ->
      Some { smty with
             pmty_attributes = synthetic_pure_attr :: smty.pmty_attributes }
  | _ -> None

let rec mark_mexp_pure (smod : Parsetree.module_expr) =
  match smod.pmod_desc with
  | Pmod_functor (Named _, _) ->
      Some { smod with
             pmod_attributes = synthetic_pure_attr :: smod.pmod_attributes }
  | Pmod_constraint (body, smty, modes) ->
      let body' = mark_mexp_pure body in
      let smty' = Option.bind smty mark_mty_pure in
      if Option.is_none body' && Option.is_none smty' then None
      else
        let body = Option.value body' ~default:body in
        let smty = match smty' with Some _ -> smty' | None -> smty in
        Some { smod with pmod_desc = Pmod_constraint (body, smty, modes) }
  | _ -> None

let mark_chain_pure mark x = Option.value (mark x) ~default:x

(* An item attribute [[@@pure]] marks the item's module (type). *)
let apply_pure_item_attr attrs mark x =
  match List.find_opt is_pure_attr attrs with
  | None -> x
  | Some attr ->
      match mark x with
      | Some x -> ignore (has_pure_attr [attr] : bool); x
      | None -> x

let mark_pure_structure_item (item : Parsetree.structure_item) =
  match item.pstr_desc with
  | Pstr_module pmb ->
      let pmb_expr =
        apply_pure_item_attr pmb.pmb_attributes mark_mexp_pure pmb.pmb_expr
      in
      { item with pstr_desc = Pstr_module { pmb with pmb_expr } }
  | Pstr_recmodule pmbs ->
      let pmbs =
        List.map (fun (pmb : Parsetree.module_binding) ->
            let pmb_expr =
              apply_pure_item_attr pmb.pmb_attributes mark_mexp_pure
                pmb.pmb_expr
            in
            { pmb with pmb_expr })
          pmbs
      in
      { item with pstr_desc = Pstr_recmodule pmbs }
  | Pstr_modtype ({ pmtd_type = Some smty; _ } as pmtd) ->
      let smty = apply_pure_item_attr pmtd.pmtd_attributes mark_mty_pure smty in
      { item with pstr_desc = Pstr_modtype { pmtd with pmtd_type = Some smty } }
  | _ -> item

let mark_pure_signature_item (item : Parsetree.signature_item) =
  let mark_decl (pmd : Parsetree.module_declaration) =
    { pmd with
      pmd_type =
        apply_pure_item_attr pmd.pmd_attributes mark_mty_pure pmd.pmd_type }
  in
  match item.psig_desc with
  | Psig_module pmd -> { item with psig_desc = Psig_module (mark_decl pmd) }
  | Psig_recmodule pmds ->
      { item with psig_desc = Psig_recmodule (List.map mark_decl pmds) }
  | Psig_modtype ({ pmtd_type = Some smty; _ } as pmtd) ->
      let smty = apply_pure_item_attr pmtd.pmtd_attributes mark_mty_pure smty in
      { item with psig_desc = Psig_modtype { pmtd with pmtd_type = Some smty } }
  | _ -> item

(* What is known about the body of an applicative functor being typed. *)
type pure_functor_info =
  { pf_marked : bool;
    (* The first side effect found (other than applying an impure functor),
       as a short reason and a detail. *)
    mutable pf_impure : (string * string) option;
    (* Some bindings are pure only by the [stateless] typing (only known when
       logging). *)
    mutable pf_stateless : bool;
    (* The impure functors applied, as "uid=path". *)
    mutable pf_apps : string list }

(* The applicative functor whose body is being typed, if any. *)
let pf_current : pure_functor_info option ref = ref None

(* The functors typed, indexed by location, for -pure-functor-log. *)
let pf_infos : (Location.t, pure_functor_info) Hashtbl.t = Hashtbl.create 16

let pf_context ~funct_body = if funct_body then !pf_current else None

let impure_reason_message reason detail =
  match reason with
  | "eval" -> "This expression is not a pure value."
  | "unit-binding" ->
      "This binding binds no variables, and its expression is not a pure \
       value."
  | "binding" -> "This expression is neither a pure value nor stateless."
  | "extension" -> "This defines a fresh extension constructor."
  | "generative-app" -> "This applies a generative functor."
  | "app" ->
      Printf.sprintf "This applies the functor %s, which is not pure." detail
  | "include-functor" ->
      "This includes a functor that is not pure."
  | "unpack" ->
      "This unpacks an expression that is neither a pure value nor stateless."
  | "class" -> "This class definition performs computation."
  | _ -> "This has side effects."

(* Record a side effect in the body of the current functor, an error if it is
   marked pure. *)
let pf_note_impure ~funct_body ?(detail = "") env loc reason =
  match pf_context ~funct_body with
  | None -> ()
  | Some info ->
      if info.pf_marked then
        Error.log_and_raise loc env
          (Impure_in_pure_functor (impure_reason_message reason detail))
      else if Option.is_none info.pf_impure then
        info.pf_impure <- Some (reason, detail)

let rec head_functor_path : Path.t -> Path.t = function
  | Papply (f, _) -> head_functor_path f
  | (Pident _ | Pdot _ | Pextra_ty _) as p -> p

let functor_path_string path env =
  match path with
  | None -> "?=?"
  | Some p ->
      Env.module_uid_string (head_functor_path p) env ^ "=" ^ Path.name p

(* Record the application of a functor of kind [kind], at [path] if it is
   one. *)
let pf_note_application ~funct_body env loc path kind =
  if not (Functor_kind.is_pure kind) then
    match pf_context ~funct_body with
    | None -> ()
    | Some info ->
        let name = Option.fold ~none:"?" ~some:Path.name path in
        if info.pf_marked then
          Error.log_and_raise loc env
            (Impure_in_pure_functor (impure_reason_message "app" name))
        else
          info.pf_apps <- functor_path_string path env :: info.pf_apps

(* Type some code (bindings or an unpacked expression) in the body of the
   current functor. [pure] says whether the result has no side effects;
   [binds] whether it binds variables. If it does not have side effects, it
   may still be acceptable if it typechecks as [stateless]. *)
let pf_type_with_stateless ~info ~env ~reason ~describe ~normal ~pure
    ~binds ~stateless =
  if info.pf_marked then begin
    let error reason res =
      let loc, detail = describe res in
      Error.log_and_raise loc env
        (Impure_in_pure_functor (impure_reason_message reason detail))
    in
    type_pure_or_stateless ~normal
      ~check:(fun res ->
        if pure res then Ok ()
        else if binds res then Error res
        else error "unit-binding" res)
      ~stateless ~on_impure:(error reason) ~on_stateless:ignore ()
  end else begin
    let res = normal () in
    if not (pure res) then begin
      let loc, detail = describe res in
      if not (binds res) then
        pf_note_impure ~funct_body:true env loc "unit-binding" ~detail
      else if Env.logging_pure_functors () then begin
        let snap = snapshot_typing () in
        match try_typing stateless with
        | Some _ -> backtrack_typing snap; info.pf_stateless <- true
        | None -> pf_note_impure ~funct_body:true env loc reason ~detail
      end
      else pf_note_impure ~funct_body:true env loc reason ~detail
    end;
    res
  end

(* Type the body of the functor at [loc] with [f]. *)
let with_pure_functor_info ~marked ~named loc f =
  let info =
    if named then
      Some { pf_marked = marked; pf_impure = None; pf_stateless = false;
             pf_apps = [] }
    else None
  in
  Option.iter (fun info ->
      if Env.logging_pure_functors () then Hashtbl.replace pf_infos loc info)
    info;
  let saved = !pf_current in
  pf_current := info;
  let res = Misc.try_finally f ~always:(fun () -> pf_current := saved) in
  res, info

(* The purity of a functor with body [body] (of type [body_mty]), given what
   is known about its body. The functors in a curried chain have the same
   purity as the last one. *)
let functor_purity_of_body env info body_mty : Functor_purity.t =
  match info with
  | None -> Impure
  | Some info ->
      if info.pf_marked then Pure_marked
      else if Option.is_none info.pf_impure && not info.pf_stateless
              && info.pf_apps = []
              && (match Mtype.scrape_alias env body_mty with
                  | Mty_functor (Named _, _, _, kind) ->
                      Functor_kind.is_pure kind
                  | Mty_functor (Unit, _, _, _) | Mty_ident _
                  | Mty_signature _ | Mty_alias _ | Mty_strengthen _ -> true)
      then Pure_inferred
      else Impure

(* -pure-functor-log: the class of each applicative functor definition, and
   where to add [[@@pure]] to its definition and declarations. *)

let rec count_functor_params_mty (smty : Parsetree.module_type) =
  match smty.pmty_desc with
  | Pmty_functor (Named _, res, _) -> 1 + count_functor_params_mty res
  | _ -> 0

let rec count_functor_params_mexp (smod : Parsetree.module_expr) =
  match smod.pmod_desc with
  | Pmod_functor (Named _, body) -> 1 + count_functor_params_mexp body
  | Pmod_constraint (body, _, _) -> count_functor_params_mexp body
  | _ -> 0

let pf_census_line fields =
  Env.pure_functor_census_line (String.concat "\t" fields ^ "\n")

let pf_edit_line kind uid (loc : Location.t) nparams =
  let pos = loc.loc_end in
  pf_census_line
    [ (if loc.loc_ghost then "GHOST-" ^ kind else kind); uid; pos.pos_fname;
      Int.to_string pos.pos_cnum; "item-attr"; Int.to_string nparams ]

let nonempty = function "" -> "-" | s -> s

let log_pure_functor_def ~name (smodl : Parsetree.module_expr) modl md_uid
    (loc : Location.t) =
  if Env.logging_pure_functors () then begin
    let nparams = count_functor_params_mexp smodl in
    if nparams > 0 then begin
      let uid = uid_to_string md_uid in
      Clflags.pure_functor_def_uids := uid :: !Clflags.pure_functor_def_uids;
      let rec strip m =
        match m.mod_desc with
        | Tmod_constraint (m, _, _, _) -> strip m
        | _ -> m
      in
      let purity : Functor_purity.t =
        match (strip modl).mod_type with
        | Mty_functor (_, _, _, kind) -> Functor_kind.purity kind
        | _ -> Impure
      in
      let infos =
        List.filter_map (Hashtbl.find_opt pf_infos) (functor_chain_locs modl)
      in
      let impure = List.find_map (fun i -> i.pf_impure) infos in
      let apps = List.concat_map (fun i -> List.rev i.pf_apps) infos in
      let stateless = List.exists (fun i -> i.pf_stateless) infos in
      let cls, reason, detail =
        match purity with
        | Pure_marked -> "marked", "-", "-"
        | Pure_inferred -> "inferred", "-", "-"
        | Impure ->
            match impure with
            | Some (reason, detail) -> "impure", reason, nonempty detail
            | None ->
                if apps <> [] then
                  "impure", (if stateless then "app-stateless" else "app"), "-"
                else if stateless then "needs-annotation", "stateless", "-"
                else "impure", "result", "-"
      in
      let pos = loc.loc_start in
      pf_census_line
        [ "PFCLASS"; uid; Option.value name ~default:"_";
          Printf.sprintf "%s:%d:%d" pos.pos_fname pos.pos_lnum
            (pos.pos_cnum - pos.pos_bol);
          Bool.to_string loc.loc_ghost; cls; reason; detail;
          nonempty (String.concat "," apps); Int.to_string nparams ];
      match purity with
      | Pure_marked -> ()
      | Pure_inferred | Impure -> pf_edit_line "PFDEF" uid loc nparams
    end
  end

let log_pure_functor_decl (pmd : Parsetree.module_declaration) md_uid =
  if Env.logging_pure_functors () then begin
    let nparams = count_functor_params_mty pmd.pmd_type in
    if nparams > 0
    && not (List.exists is_pure_attr pmd.pmd_type.pmty_attributes)
    then begin
      let uid = uid_to_string md_uid in
      Clflags.pure_functor_def_uids := uid :: !Clflags.pure_functor_def_uids;
      pf_edit_line "PFSIG" uid pmd.pmd_loc nparams
    end
  end

let check_for_generated_type_or_jkind ~funct_body env loc mty exn =
  if funct_body then
    match Mtype.Contains_type_or_jkind.check env mty with
    | None -> ()
    | Some tj ->
        Error.log_and_raise loc env (exn tj)

let include_functor_input_repr env sig_acc input_coercion =
  (* build the input representation from the sorts of items in [sig_acc] *)
  let items =
    List.fold_left
      (fun items item -> Ident.Map.add (signature_item_id item) item items)
      Ident.Map.empty sig_acc
  in
  List.map
    (fun (id, cc) ->
       match cc with
       | Tcoerce_alias _ -> Jkind.Sort.(of_const Const.for_module)
       | Tcoerce_primitive _ -> Jkind.Sort.(of_const Const.for_primitive)
       | Tcoerce_none | Tcoerce_structure _ | Tcoerce_functor _
       | Tcoerce_kindtemplate _ | Tcoerce_invalid ->
         match
           Env.sort_of_signature_item ~why:Structure_item env
             (Subst.Lazy.of_signature_item (Ident.Map.find id items))
         with
         | Ok (Some sort) -> sort
         | Ok None ->
           Misc.fatal_error
             "include_functor_input_repr: item absent at runtime"
         | Error _ ->
           (* unreachable: structure items must be representable *)
           Misc.fatal_error
             "include_functor_input_repr: unrepresentable item")
    input_coercion
  |> Array.of_list

(* Extract the signature and the mode of a functor's return, given the signature
   [sig_acc] and mode [md_mode] of the functor argument. [funct_mode] is the
   mode of the functor expression itself. [input_repr] computes the
   representation of the functor's argument from its coercion. *)
let extract_sig_functor_open funct_body env loc mty sig_acc md_mode
      ~funct_mode ~input_repr =
  let sig_acc = List.rev sig_acc in
  (* Applying the functor runs its body, which can perform a free effect if the
     functor closes over a yielding value (its own mode) or if the enclosing
     structure it is applied to is yielding (the argument's mode). *)
  let yielding =
    let yielding m =
      Yielding.disallow_right (With_regionality.proj_comonadic Yielding m)
    in
    Ctype.create_yielding_mode_l
      (Yielding.join [yielding funct_mode; yielding md_mode])
  in
  match Mtype.scrape_alias env mty with
  | Mty_functor (Named (param, mty_param, mm_param),
                 mty_result, mm_result, kind)
    as mty_func ->
      let staticity = Functor_kind.staticity kind in
      let sg_param =
        match Mtype.scrape env mty_param with
        | Mty_signature sg_param -> sg_param
        | _ ->
            Error.log_and_raise loc env
              (Signature_parameter_expected mty_func)
      in
      let mm_param = mm_param |> with_locality_as_regionality in
      let input_coercion =
        try
          Includemod.include_functor_signatures ~mark:true env
            sig_acc sg_param ~modes:(Specific ((md_mode, None), mm_param))
        with Includemod.Error msg ->
          Error.log_and_raise loc env (Not_included_functor msg)
      in
      let input_repr = input_repr input_coercion in
      (* We must scrape the result type in an environment expanded with the
         parameter type (to avoid `Not_found` exceptions when it is referenced).
         Because we don't have an actual parameter, we create definitions for
         the parameter's types with [sig_make_manifest].  References to this
         fake parameter are eliminated later.  *)
      let extended_env =
        match param with
        | None -> env
        | Some id ->
          let sg_param = Mtype.sig_make_manifest sig_acc in
          Env.add_module ~arg:true id Mp_present (Mty_signature sg_param) env
      in
      let incl_kind, sg_result, mm_result =
        (* Accept functor types of the forms:
              sig..end -> sig..end
           and
              sig..end -> () -> sig..end *)
        match Mtype.scrape extended_env mty_result with
        | Mty_signature sg_result ->
            Tincl_functor { input_coercion; input_repr; yielding; staticity },
            sg_result, mm_result
        | Mty_functor (Unit, mty_result, mm_result, kind') -> begin
            assert (Functor_kind.staticity kind' = Staticity.Dynamic);
            check_for_generated_type_or_jkind ~funct_body env loc mty
              (fun tj -> Not_includable_in_functor_body tj);
            match Mtype.scrape extended_env mty_result with
            | Mty_signature sg_result ->
              Tincl_gen_functor { input_coercion; input_repr;
                                  yielding; staticity },
              sg_result, mm_result
            | sg ->
                Error.log_and_raise loc env
                  (Signature_result_expected
                     (Mty_functor (Unit, sg, mm_result,
                                   Functor_kind.dynamic)))
          end
        | sg ->
            Error.log_and_raise loc env (Signature_result_expected sg)
      in
      (* Here we eliminate references to the non-existent parameter module using
         [nondep_sig]. *)
      let sg =
        match param with
        | None -> sg_result
        | Some id ->
          try Mtype.nondep_sig extended_env [id] sg_result
          with Ctype.Nondep_cannot_erase _ ->
            Error.log_and_raise loc env
              (Cannot_eliminate_dependency (Functor_included, mty_func))
      in
      let mm = mm_result |> with_locality_as_regionality in
      (sg, mm, incl_kind, kind)
  | Mty_functor (Unit,_,_,_) as mty ->
      Error.log_and_raise loc env
        (Signature_parameter_expected mty)
  | Mty_alias path ->
      Error.log_and_raise loc env (Cannot_scrape_alias path)
  | mty ->
      Error.log_and_raise loc env (Functor_expected mty)

(* Compute the environment after opening a module *)

let type_open_ ?(used_slot=ref false) ?(toplevel=false) ovf env loc lid =
  Env.open_signature ~loc ~used_slot ~toplevel ovf lid env

let initial_env ~loc ~initially_opened_module ~scope_args =
  let env = Lazy.force Env.initial in
  let open_module env m =
    let open Asttypes in
    let lexbuf = Lexing.from_string m in
    let txt =
      Location.init lexbuf (Printf.sprintf "command line argument: -open %S" m);
      Parse.simple_module_path lexbuf
    in
    try
      let _, _, newenv = type_open_ Override env loc {txt;loc} in
      newenv
    with
      (Typetexp.Error.In_context _
      | Cmi_format.Error _
      | Env.Error.In_context _
      | Persistent_env.Error _) as exn when !Clflags.typing_recovery ->
        (* Handles errors when the file is empty (but the context is
           incorrect). If the error has already been logged, it will
           be overwritten by the final set. *)
        Typing_recovery.log_or_raise exn;
        env
  in
  let process_open_arg env (arg : Clflags.scope_arg) =
    match arg with
    | Open m -> open_module env m
    | Open_cmi { path; cmx_guaranteed } ->
        let _, env = Env.open_pers_signature_cmi ~cmx_guaranteed path env in
        env
    | Open_global intf ->
        Env.open_global ~loc (Compilation_unit.Name.of_string intf) env
    | Bind (name, intf) ->
        Env.bind_unit name (Compilation_unit.Name.of_string intf) env
  in
  let add_units env units =
    String.Set.fold
      (fun name env ->
         Env.add_persistent_structure (Ident.create_persistent name) env)
      units
      env
  in
  let { Load_path.dirs; basenames } = Load_path.get_visible () in
  let units =
    List.map Env.persistent_structures_of_dir (dirs)
  in
  let env, units =
    match initially_opened_module with
    | None -> (env, units)
    | Some m ->
        (* Locate the directory that contains [m], adds the units it
           contains to the environment and open [m] in the resulting
           environment. *)
        let rec loop before after =
          match after with
          | [] -> None
          | units :: after ->
              if String.Set.mem m units then
                Some (units, List.rev_append before after)
              else
                loop (units :: before) after
        in
        let env, units =
          match loop [] units with
          | None ->
              (env, units)
          | Some (units_containing_m, other_units) ->
              (add_units env units_containing_m, other_units)
        in
        (open_module env m, units)
  in
  let env = List.fold_left add_units env units in
  (* Adding [basenames] after [initially_opened_module] check, since the
     [initially_opened_module] cannot come from [basenames] (hence no need to
     search for it in there). *)
  let units_from_filenames =
    Env.persistent_structures_of_basenames basenames in
  let env = add_units env units_from_filenames in
  (* Process [-open] and [-open-cmi] in command-line order, so an [-open]
     can refer to a module brought into scope by an earlier [-open-cmi]
     (and vice-versa: a later [-open-cmi] shadows an earlier [-open]).
     Likewise for [-open-global] and [-bind]. *)
  List.fold_left process_open_arg env scope_args

let type_open_descr ?used_slot ?toplevel env sod =
  let (path, _, newenv) =
    Builtin_attributes.warning_scope sod.popen_attributes
      (fun () ->
         type_open_ ?used_slot ?toplevel sod.popen_override env sod.popen_loc
           sod.popen_expr
      )
  in
  let od =
    {
      open_expr = (path, sod.popen_expr);
      open_bound_items = [];
      open_items_repr = [||];
      open_override = sod.popen_override;
      open_env = newenv;
      open_attributes = sod.popen_attributes;
      open_loc = sod.popen_loc;
    }
  in
  (od, newenv)

(* Forward declaration, to be filled in by type_module_type_of *)
let type_module_type_of_fwd :
    (Env.t -> Parsetree.module_expr ->
      Typedtree.module_expr * Types.module_type) ref
  = ref (fun _env _m -> assert false)

(* Additional validity checks on type definitions arising from
   recursive modules *)

let check_recmod_decls env decls =
  let recmod_ids = List.map fst decls in
  List.iter
    (fun (id, md) ->
      let (~types, ~jkinds) =
        Mtype.type_and_jkind_paths env (Pident id) md.Types.md_type
      in
      List.iter
        (fun path ->
          Typedecl.check_recmod_typedecl env md.Types.md_loc recmod_ids
                                         path (Env.find_type path env))
        types;
      List.iter
        (fun path ->
          Typedecl.check_recmod_jkind_decl env md.Types.md_loc recmod_ids
                                           path (Env.find_jkind path env))
        jkinds)
    decls

(* Merge one "with" constraint in a signature *)

let check_type_decl env sg loc id row_id newdecl decl =
  let fresh_id = Ident.rename id in
  let path = Pident fresh_id in
  let sub = Subst.add_type id path Subst.identity in
  let fresh_row_id, sub =
    match row_id with
    | None -> None, sub
    | Some id ->
      let fresh_row_id = Some (Ident.rename id) in
      let sub = Subst.add_type id (Pident fresh_id) sub in
      fresh_row_id, sub
  in
  let newdecl = Subst.type_declaration sub newdecl in
  let decl = Subst.type_declaration sub decl in
  let sg = List.map (Subst.signature_item Keep sub) sg in
  let env = Env.add_type ~check:false fresh_id newdecl env in
  let env =
    match fresh_row_id with
    | None -> env
    | Some fresh_row_id -> Env.add_type ~check:false fresh_row_id newdecl env
  in
  let env = Env.add_signature sg env in
  Includemod.type_declarations ~mark:true ~loc env fresh_id newdecl decl;
  Typedecl.check_coherence env loc path newdecl
    (* The use of [check_coherence] here skips the manifest subkind check
       in [narrow_to_manifest_jkind], but that's ok, because this check already
       has happened in [Includemod.type_declarations]. *)

let check_jkind_decl env loc id ~orig_decl ~new_decl =
  Includemod.jkind_declarations ~loc env ~mark:true id new_decl orig_decl

let make_variance p n i =
  let open Variance in
  set_if p May_pos (set_if n May_neg (set_if i Inj null))

let rec iter_path_apply p ~f =
  match p with
  | Pident _ -> ()
  | Pdot (p, _) -> iter_path_apply p ~f
  | Papply (p1, p2) ->
     iter_path_apply p1 ~f;
     iter_path_apply p2 ~f;
     f p1 p2 (* after recursing, so we know both paths are well typed *)
  | Pextra_ty (p, t) ->
     match t with
     | Punboxed_ty -> iter_path_apply p ~f
     | Pcstr_ty _ | Pext_ty -> assert false

let path_is_strict_prefix =
  let rec list_is_strict_prefix l ~prefix =
    match l, prefix with
    | [], [] -> false
    | _ :: _, [] -> true
    | [], _ :: _ -> false
    | s1 :: t1, s2 :: t2 ->
       String.equal s1 s2 && list_is_strict_prefix t1 ~prefix:t2
  in
  fun path ~prefix ->
    match Path.flatten path, Path.flatten prefix with
    | `Contains_apply, _ | _, `Contains_apply -> false
    | `Ok (ident1, l1), `Ok (ident2, l2) ->
       Ident.same ident1 ident2
       && list_is_strict_prefix l1 ~prefix:l2

let rec instance_name ~loc env syntax =
  let { pmod_instance_head = head; pmod_instance_args = args } = syntax in
  let args =
    List.map
      (fun (param, value) : Global_module.Name.argument ->
         { param = Global_module.Parameter_name.of_string param;
           value = instance_name ~loc env value })
      args
  in
  match Global_module.Name.create head args with
  | Ok name -> name
  | Error (Duplicate { name; value1 = _; value2 = _ }) ->
      Error.log_and_raise loc env (Duplicate_parameter_name name)

let iterator_with_env super env =
  let env = ref (lazy env) in
  env, { super with
    Btype.it_signature = (fun self sg ->
      (* add all items to the env before recursing down, to handle recursive
         definitions *)
      let env_before = !env in
      env := lazy (Env.add_signature sg (Lazy.force env_before));
      super.Btype.it_signature self sg;
      env := env_before
    );
    Btype.it_module_type = (fun self -> function
    | Mty_functor (param, mty_body, _, _) ->
      let env_before = !env in
      begin match param with
      | Unit -> ()
      | Named (param, mty_arg, mm_arg) ->
        self.Btype.it_module_type self mty_arg;
        let mode =
          Mode.(
            with_locality_as_regionality mm_arg
            |> With_regionality.disallow_right)
        in
        match param with
        | None -> ()
        | Some id ->
          env := lazy (Env.add_module ~arg:true id Mp_present
                       mty_arg ~mode (Lazy.force env_before))
      end;
      self.Btype.it_module_type self mty_body;
      env := env_before;
    | mty ->
      super.Btype.it_module_type self mty
    )
  }

let retype_applicative_functor_type ~loc env funct arg =
  let mty_functor = (Env.find_module funct env).md_type in
  let mty_arg = (Env.find_module arg env).md_type in
  let mty_param =
    match Mtype.scrape_alias env mty_functor with
    | Mty_functor (Named (_, mty_param, _), _, _, _) -> mty_param
    | _ -> assert false (* could trigger due to MPR#7611 *)
  in
  Includemod.check_functor_application ~loc env mty_arg arg mty_param

(* When doing a deep destructive substitution with type M.N.t := .., we change M
   and M.N and so we have to check that uses of the modules other than just
   extracting components from them still make sense. There are only two such
   kinds of uses:
   - applicative functor types/kinds: F(M).t or F(M).k might not be well typed
     anymore
   - aliases: module A = M still makes sense but it doesn't mean the same thing
     anymore, so it's forbidden until it's clear what we should do with it.
   This function would be called with M.N.t and N.t to check for these uses. *)
let check_usage_of_path_of_substituted_item paths ~loc ~lid env super =
    { super with
      Btype.it_signature_item = (fun self -> function
      | Sig_module (id, _, { md_type = Mty_alias aliased_path; _ }, _, _, _)
        when List.exists
               (fun path -> path_is_strict_prefix path ~prefix:aliased_path)
               paths
        ->
         let e = With_changes_module_alias (lid.txt, id, aliased_path) in
         Error.log_and_raise loc (Lazy.force !env) e
      | sig_item ->
         super.Btype.it_signature_item self sig_item
      );
      Btype.it_path = (fun referenced_path ->
        iter_path_apply referenced_path ~f:(fun funct arg ->
          if List.exists
               (fun path -> path_is_strict_prefix path ~prefix:arg)
               paths
          then
            let env = Lazy.force !env in
            match retype_applicative_functor_type ~loc env funct arg with
            | None -> ()
            | Some explanation ->
                (Error.log_and_raise loc env
                   (With_makes_applicative_functor_ill_typed
                      (lid.txt, referenced_path, explanation)))));
    }

let do_check_after_substitution env ~loc ~lid paths sg =
  with_type_mark begin fun mark ->
  let env, iterator = iterator_with_env (Btype.type_iterators mark) env in
  let last, rest = match List.rev paths with
    | [] -> assert false
    | last :: rest -> last, rest
  in
  (* The last item is the one that's removed. We don't need to check how
        it's used since it's replaced by a more specific type/module. *)
  assert (match last with Pident _ -> true | _ -> false);
  let iterator = match rest with
    | [] -> iterator
    | _ :: _ ->
        check_usage_of_path_of_substituted_item rest ~loc ~lid env iterator
  in
  iterator.Btype.it_signature iterator sg
  end

(* -pure-functor-args. *)

(* Calls [f funct arg] for every functor application [funct(arg)] in the
   paths of a module type. *)
let iter_module_type_applications f mty =
  with_type_mark begin fun mark ->
    let super = Btype.type_iterators mark in
    let rec on_path (p : Path.t) =
      match p with
      | Pident _ -> ()
      | Pdot (p, _) | Pextra_ty (p, _) -> on_path p
      | Papply (p1, p2) -> on_path p1; on_path p2; f p1 p2
    in
    let it = { super with Btype.it_path = on_path } in
    it.Btype.it_module_type it mty
  end

let rec path_mentions ~prefix (p : Path.t) =
  Path.same prefix p
  || match p with
     | Pident _ -> false
     | Pdot (q, _) | Pextra_ty (q, _) -> path_mentions ~prefix q
     | Papply (f, a) -> path_mentions ~prefix f || path_mentions ~prefix a

let impure_applied_functors env path =
  List.filter (fun (_, purity) ->
      match (purity : Functor_purity.t option) with
      | Some (Pure_inferred | Pure_marked) -> false
      | Some Impure | None -> true)
    (Env.applied_functors env path)

(* A destructive substitution [S with module X := P] replaces [X] by [P]: if
   [P] applies an impure functor, [X] must not appear in the argument of a
   functor application in [S]. *)
let check_module_substitution ~loc ~error env paths path sg =
  if Env.enforcing_pure_functor_args () || Env.logging_pure_functors () then
    match impure_applied_functors env path with
    | [] -> ()
    | (first_inner, _) :: _ as impure ->
        iter_module_type_applications (fun funct arg ->
            if List.exists (fun prefix -> path_mentions ~prefix arg) paths
            then begin
              if Env.logging_pure_functors () then
                List.iter (fun (inner, purity) ->
                    Env.log_nested_application env ~ctx:"subst"
                      ~outer:(Some funct) ~inner ~purity ~arg:path loc)
                  impure;
              if Env.enforcing_pure_functor_args () then
                Error.log_and_raise loc env
                  (error (Papply (funct, arg)) first_inner)
            end)
          (Mty_signature sg)

let check_destructive_module_substitution ~loc ~lid env paths path sg =
  check_module_substitution ~loc env paths path sg
    ~error:(fun path inner ->
      With_makes_impure_functor_argument (lid.txt, path, inner))

(* The modules of a functor body (a structure, with [env] its environment)
   defined as module paths outside it, by their names: [module X = P] for a
   functor parameter [P] (a copy of [P], not an alias), or [module W = M (P)]
   for a pure [M]. Such a module is the module of that path: [P] itself, or
   the same result as any other application of the pure [M] to [P]. Sealed
   modules ([module X = (P : S)]) and modules of signatures (e.g.
   [S with module X = P], whose implementation may differ) don't count. *)
let module_copies_in_functor_body env (body : Typedtree.module_expr) =
  let rec copy_path (me : Typedtree.module_expr) : Path.t option =
    match me.mod_desc with
    | Tmod_ident (p, _) -> Some p
    | Tmod_constraint (me, _, Tmodtype_implicit, _) -> copy_path me
    | Tmod_apply (f, arg, _, _, _) when !Clflags.applicative_functors ->
        let pure =
          match Mtype.scrape_alias env f.mod_type with
          | Mty_functor (_, _, _, kind) -> Functor_kind.is_pure kind
          | _ -> false
          | exception Not_found -> false
        in
        if not pure then None
        else begin match copy_path f, copy_path arg with
          | Some f, Some arg -> Some (Path.Papply (f, arg))
          | _ -> None
        end
    | Tmod_constraint _ | Tmod_structure _ | Tmod_functor _ | Tmod_apply _
    | Tmod_apply_unit _ | Tmod_unpack _ -> None
  in
  let outside p =
    List.for_all (fun id ->
        match Env.find_module (Pident id) env with
        | _ -> true
        | exception Not_found -> false)
      (Path.heads p)
  in
  let remove names copies =
    let rec prefix l1 l2 =
      match l1, l2 with
      | [], _ -> true
      | x :: l1, y :: l2 -> String.equal x y && prefix l1 l2
      | _ :: _, [] -> false
    in
    List.filter (fun (n, _) -> not (prefix names n)) copies
  in
  let remove_sig prefix sg copies =
    List.fold_left (fun copies -> function
        | Sig_module (id, _, _, _, _, _) ->
            remove (prefix @ [Ident.name id]) copies
        | _ -> copies)
      copies sg
  in
  (* The names of the modules of the body, to resolve paths through earlier
     copies (e.g. [module W = M (L)] after [module L = P]). *)
  let idents = ref [] in
  let rec names_of (q : Path.t) =
    match q with
    | Pident id ->
        List.find_map
          (fun (id', n) -> if Ident.same id id' then Some n else None)
          !idents
    | Pdot (q, s) -> Option.map (fun n -> n @ [s]) (names_of q)
    | Papply _ | Pextra_ty _ -> None
  in
  let rec subst copies (q : Path.t) : Path.t =
    match
      Option.bind (names_of q) (fun n -> List.assoc_opt n copies)
    with
    | Some p -> p
    | None ->
        match q with
        | Pident _ -> q
        | Pdot (q, s) -> Pdot (subst copies q, s)
        | Papply (f, a) -> Papply (subst copies f, subst copies a)
        | Pextra_ty (q, e) -> Pextra_ty (subst copies q, e)
  in
  (* Structures with shadowed items are wrapped in an implicit constraint. *)
  let rec structure_of (me : Typedtree.module_expr) =
    match me.mod_desc with
    | Tmod_structure str -> Some str
    | Tmod_constraint (me, _, Tmodtype_implicit, _) -> structure_of me
    | _ -> None
  in
  let rec structure prefix copies (str : Typedtree.structure) =
    List.fold_left (fun copies (item : Typedtree.structure_item) ->
        match item.str_desc with
        | Tstr_module { mb_id = Some id; mb_expr; _ } ->
            let names = prefix @ [Ident.name id] in
            let copies = remove names copies in
            let copies =
              match Option.map (subst copies) (copy_path mb_expr) with
              | Some p when outside p -> (names, p) :: copies
              | _ -> copies
            in
            idents := (id, names) :: !idents;
            begin match structure_of mb_expr with
            | Some str -> structure names copies str
            | None -> copies
            end
        | Tstr_recmodule mbs ->
            List.fold_left (fun copies (mb : Typedtree.module_binding) ->
                match mb.mb_id with
                | Some id -> remove (prefix @ [Ident.name id]) copies
                | None -> copies)
              copies mbs
        | Tstr_include incl ->
            (* [include P] binds the modules of [P]. *)
            let copies = remove_sig prefix incl.incl_type copies in
            List.iter (function
                | Sig_module (id, _, _, _, _, _) ->
                    idents := (id, prefix @ [Ident.name id]) :: !idents
                | _ -> ())
              incl.incl_type;
            let path =
              match incl.incl_kind with
              | Tincl_structure ->
                  Option.map (subst copies) (copy_path incl.incl_mod)
              | Tincl_functor _ | Tincl_gen_functor _ -> None
            in
            begin match path with
            | Some p when outside p ->
                List.fold_left (fun copies -> function
                    | Sig_module (id, _, _, _, _, _) ->
                        (prefix @ [Ident.name id],
                         Path.Pdot (p, Ident.name id)) :: copies
                    | _ -> copies)
                  copies incl.incl_type
            | _ -> copies
            end
        | _ -> copies)
      copies str.str_items
  in
  match structure_of body with
  | Some str -> structure [] [] str
  | None -> []

(* -pure-functor-args: the result of an impure functor (definition or functor
   type) loses the paths that apply functors to its own modules (see
   [Mtype.remove_own_applications]): otherwise [F(A).u] could expand to
   [G(F(A).N).t]. *)
let clean_impure_functor_result ?body ~loc env (kind : Functor_kind.t) mty =
  if not (Env.enforcing_pure_functor_args ()) || Functor_kind.is_pure kind
  then mty
  else
    match Mtype.find_own_application env mty with
    | None -> mty
    | Some path ->
        let copies =
          match body with
          | None -> []
          | Some body -> module_copies_in_functor_body env body
        in
        match Mtype.remove_own_applications ~copies env mty with
        | mty -> mty
        | exception Mtype.Cannot_remove_own_application (bad, item) ->
            Error.log_and_raise loc env
              (Impure_functor_applies_own_module
                 (Option.value bad ~default:path, item))

(* With -pure-functor-log, log the applications of own modules in the result
   of the impure functor (definition or declaration) with uid [md_uid] and
   type [mty]. *)
let log_pure_functor_own_applications env md_uid mty =
  if Env.logging_pure_functors () then begin
    let rec innermost (mty : Types.module_type) =
      match mty with
      | Mty_functor (Named _, res, _, kind) ->
          if Functor_kind.is_pure kind then None
          else begin match res with
            | Mty_functor (Named _, _, _, _) -> innermost res
            | _ -> Some res
          end
      | Mty_functor (Unit, _, _, _) | Mty_ident _ | Mty_signature _
      | Mty_alias _ | Mty_strengthen _ -> None
    in
    match innermost mty with
    | None -> ()
    | Some res ->
        match Mtype.find_own_application env res with
        | None -> ()
        | Some path ->
            let arg =
              match path with Papply (_, arg) -> Path.name arg | _ -> "?"
            in
            pf_census_line
              [ "PFSELF"; uid_to_string md_uid; Path.name path; arg ]
  end

let check_usage_after_substitution env ~loc ~lid paths sg =
  match paths with
  | [_] -> ()
  | _ -> do_check_after_substitution env ~loc ~lid paths sg

(* After substitution one also needs to re-check the well-foundedness
   of type declarations in recursive modules *)
let rec extract_next_modules = function
  | Sig_module (id, _, mty, Trec_next, _, _) :: rem ->
      let (id_mty_l, rem) = extract_next_modules rem in
      ((id, mty) :: id_mty_l, rem)
  | sg -> ([], sg)

let check_well_formed_module env loc context mty =
  (* Format.eprintf "@[check_well_formed_module@ %a@]@."
     Printtyp.modtype mty; *)
  let open Btype in
  let make_iterator mark =
    let rec check_signature env = function
      | [] -> ()
      | Sig_module (id, _, mty, Trec_first, _, _) :: rem ->
          let (id_mty_l, rem) = extract_next_modules rem in
          begin try
            check_recmod_decls (Lazy.force env) ((id, mty) :: id_mty_l)
          with Typedecl.Error.In_context (_, err) ->
            Error.log_and_raise loc (Lazy.force env)
              (Badly_formed_signature(context, err))
          end;
          check_signature env rem
      | _ :: rem ->
          check_signature env rem
    in
    let env, super =
      iterator_with_env (Btype.type_iterators mark) env in
    { super with
      it_type_expr = (fun self ty ->
        (* Check that an unboxed path is valid because substitutions can
           remove an unboxed version of a type.
           See [tests/typing-layouts/hash_types.ml]. *)
        begin match get_desc ty with
        | Tconstr (Pextra_ty(path, Punboxed_ty) as path_unboxed, _, _) ->
          let env = Lazy.force !env in
          begin try ignore (Env.find_type path_unboxed env) with
          | Not_found ->
            let err =
              Badly_formed_signature(context, Typedecl.No_unboxed_version path)
            in Error.log_and_raise loc env err
          end
        | _ -> ()
        end;
        super.it_type_expr self ty
      );
      it_type_declaration = (fun self td ->
        (* Optimization: the above check on [type_expr]s doesn't need to check
           unboxed versions, so we override [it_type_declaration] to skip
           [td.type_unboxed_version]. *)
        List.iter (self.it_type_expr self) td.type_params;
        Option.iter (self.it_type_expr self) td.type_manifest;
        self.it_type_kind self td.type_kind
      );
      it_signature = (fun self sg ->
        let env_before = !env in
        let env = lazy (Env.add_signature sg (Lazy.force env_before)) in
        check_signature env sg;
        super.it_signature self sg);
    }
  in
  with_type_mark (fun mark ->
    let iterator = make_iterator mark in
    iterator.it_module_type iterator mty)

let () = Env.check_well_formed_module := check_well_formed_module

let type_decl_is_alias sdecl = (* assuming no explicit constraint *)
  let eq_vars x y =
    (* Why not handle jkind annotations?

       a jkind annotation on either type variable might mean this definition
       is not an alias. Example: {v
         type ('a : value) t
         type ('a : immediate) t2 = ('a : immediate) t
       v}
       But the only way to know that t2 isn't an alias is to look at
       jkinds in the environment, which is hard to do here. So we
       conservatively say that any jkind annotations block alias
       detection.
    *)
    match x.ptyp_desc, y.ptyp_desc with
    | Ptyp_var (sx, None), Ptyp_var (sy, None) -> sx = sy
    | _, _ -> false
  in
  match sdecl.ptype_manifest with
  | Some {ptyp_desc = Ptyp_constr (lid, stl)}
       when List.length stl = List.length sdecl.ptype_params ->
    if List.for_all2 (fun x (y, _) -> eq_vars x y) stl sdecl.ptype_params
    then Some lid
    else None
  | _ -> None

let kind_decl_is_alias sdecl =
  match sdecl.pjkind_manifest with
  | Some { pjka_desc = Pjk_abbreviation lid; _ } -> Some lid
  | None
  | Some { pjka_desc =
             ( Pjk_operator _ | Pjk_default | Pjk_mod _ | Pjk_with _
             | Pjk_kind_of _ | Pjk_product _ ); _ }
    -> None

let params_are_constrained =
  let rec loop = function
    | [] -> false
    | hd :: tl ->
       match get_desc hd with
       | Tvar _ -> List.memq hd tl || loop tl
       | _ -> true
  in
  loop

let rec remove_modality_and_zero_alloc_variables_sg env ~zap_modality sg =
  let sg_item = function
    | Sig_value (id, desc, vis) ->
        let val_modalities =
          desc.val_modalities |> zap_modality |> Mode.Modality.of_const
        in
        let val_zero_alloc =
          Zero_alloc.create_const (Zero_alloc.get desc.val_zero_alloc)
        in
        let desc = {desc with val_modalities; val_zero_alloc} in
        Sig_value (id, desc, vis)
    | Sig_module (id, pres, md, re, vis, ment) ->
        let md_type =
          remove_modality_and_zero_alloc_variables_mty env ~zap_modality
            md.md_type
        in
        let md_modalities =
          md.md_modalities |> zap_modality |> Mode.Modality.of_const
        in
        let md = {md with md_type; md_modalities} in
        Sig_module (id, pres, md, re, vis, ment)
    | item -> item
  in
  List.map sg_item sg

and remove_modality_and_zero_alloc_variables_mty env ~zap_modality mty =
  match mty with
  | Mty_ident _ | Mty_alias _ ->
    (* module types with names can't have inferred modalities. *)
    mty
  | Mty_signature sg ->
    Mty_signature
      (remove_modality_and_zero_alloc_variables_sg env ~zap_modality sg)
  | Mty_functor (param, mty, mm, st) ->
    let param : Types.functor_parameter =
      match param with
      | Named (id, mty, mm) ->
          let mty =
            remove_modality_and_zero_alloc_variables_mty env
              ~zap_modality:Mode.Modality.to_const_exn mty
          in
          Named (id, mty, mm)
      | Unit -> Unit
    in
    let mty =
      remove_modality_and_zero_alloc_variables_mty env ~zap_modality mty
    in
    Mty_functor (param, mty, mm, st)
  | Mty_strengthen (mty, path, alias) ->
      let mty =
        remove_modality_and_zero_alloc_variables_mty env
          ~zap_modality:Mode.Modality.to_const_exn mty
      in
      Mty_strengthen (mty, path, alias)


module Merge = struct
  (** This module hosts the functions dealing with signature constraints. There
     are four forms :
     - type constraint [... with type t = ... ], handled by [merge_type]
     - module constraint [... with module X = ... ], handled by [merge_module]
     - module type constraints [... with module type T = ...] handled by
       [merge_modtype]
     - kind constraint [... with kind_ k = ... ], handled by [merge_jkind]

     Each constraint can be *destructive*, (with the syntax [:=]) meaning that
     the substituted identifier is removed from the signature. This imposes
     additional checks to ensure wellformedness, handled by the [post_process]
     function.

     Each constraint can be *deep*, meaning that the substituted identifier
     might be inside a submodule. This is handled by the [patch_deep_item]
     function. Deep destructive substitutions inside submodules with an alias
     signature are disallowed.

     Each constraint can be *instantiating*, if the substitution replaces an
     "abstract" field (for module constraints, "abstract" means "not already an
     alias"). If the constraint is not instantiating, equivalence checks with
     the old definition are performed.

     Finally, merging is both used in (1) "normal" mode, to build a typed tree,
     in (2) "approx" mode, during the signature approximation phase of
     typechecking recursive modules, and in (3) "package" mode, for checking
     signatures of first-class modules.

     The overall structure is similar for each form:

     1. A [patch] function is defined to identify the item to substitute, do the
     equivalence checks if needed, and optionally build the new replacement item
     (if the substitution is non-destructive)

     2. The patch is applied to the module type by using the general
     [merge_signature] function. It returns the path of the affected item (along
     with the list of all suffixes, if the substitution was deep).

     3. Some post processing is applied (actual replacement for destructive
     substitutions, wellformedness checks)

  *)

  (** For the merging of type fields [S with type P.t = tdecl], the typedtree
      for the right-hand side type declaration [tdecl] is built at the point of
      the (possibly deep) constrained item [P.t] inside [S]. It is returned as
      an extra payload by merge. Other cases (module, module types) don't use
      the payload mechanism (the payload is then [()]). *)

  let return_payload ~ghosts ~replace_by ~late_typedtree ?(paths=[]) path =
    Some ((path, path::paths, late_typedtree),
          {Signature_group.ghosts; replace_by})

  let return = return_payload ~late_typedtree:()

  let split_row_id s ghosts =
    let srow = s ^ "#row" in
    let rec split before = function
      | Sig_type(id,_,_,_) :: rest when Ident.name id = srow ->
          before, Some id, rest
      | a :: rest -> split (a::before) rest
      | [] -> before, None, []
    in
    split [] ghosts

  let unsafe_signature_subst initial_env loc sg sub =
    (* This signature will not be used directly, it will always be freshened
       by the caller. So what we do with the scope doesn't really matter. But
       making it local makes it unlikely that we will ever use the result of
       this function unfreshened without issue. *)
    match Subst.Unsafe.signature Make_local sub sg with
    | Ok x -> x
    | Error (Fcm_type_substituted_away (p,mty)) ->
        let error = With_cannot_remove_packed_modtype(p,mty) in
        Error.log_and_raise loc initial_env error

  (* After the item has been patched, post processing does the actual
     destructive substitution and checks wellformedness of the resulting
     signature *)
  let post_process ~approx ~destructive loc lid env paths sg replace =
    let sg =
      if destructive then
        (* Check that the substitution will not make the signature ill-formed *)
        let () = if not approx then
                   check_usage_after_substitution ~loc ~lid env paths sg in
        (* Actually remove the identifiers *)
        let sub = Subst.change_locs Subst.identity loc in
        let sub = List.fold_left replace sub paths in
        (* Since destructive with is implemented via substitution, we need to
          expand any type abbreviations (like strengthening) where the expanded
          form might contain the thing we need to substitute. See corresponding
          test in strengthening.ml.  *)
        let sg = Mtype.expand_to env sg paths in
        unsafe_signature_subst env loc sg sub
      else sg
    in
    (* check that the resulting signature is still wellformed *)
    let () = if not approx then
               check_well_formed_module env loc "this instantiated signature"
                 (Mty_signature sg) in
    sg

  (* Main recursive knot to handle deep merges *)
  let rec merge_signature initial_env env sg namelist loc lid
      ~patch ~destructive =
    match
      Signature_group.replace_in_place
        (patch_deep_item ~patch ~destructive
           namelist initial_env env sg loc lid) sg
    with
    | Some ((p, paths, late_typedtree), sg) -> p, paths, late_typedtree, sg
    | None ->
        Error.log_and_raise loc initial_env (With_no_component lid.txt)
    | exception Includemod.Error explanation ->
        Error.log_and_raise loc initial_env
          (With_mismatch (lid.txt, explanation))

  and patch_deep_item ~ghosts ~patch ~destructive
      namelist initial_env (env: Env.t) outer_sg loc lid item =
    match item, namelist with
    (* Shallow constraints : call the patch function *)
    | item, [s] -> patch item s env outer_sg ~ghosts

    (* Deep constraints *)
    | Sig_module(id, _, md, rs, priv, ment) as current_item, s :: namelist
      when Ident.name id = s ->
        let sig_env = Env.add_signature outer_sg env in
        let sg = extract_sig sig_env loc md.md_type in
        let subpath, paths, late_typedtree, newsg =
          merge_signature ~patch initial_env sig_env sg
            namelist loc lid ~destructive in
        let newsg =
          if destructive then
            remove_modality_and_zero_alloc_variables_sg sig_env
              ~zap_modality:Mode.Modality.zap_to_id newsg
          else
            newsg
        in
        let path = path_concat id subpath in
        begin
          match md.md_type, destructive with
          | Mty_alias _, false ->
              (* Deep non-destructive substitutions inside aliases are checked,
                 but do not change the resulting signature *)
              return_payload ~ghosts
                ~replace_by:(Some current_item) path ~late_typedtree
          | _, _ ->
              let new_md = {md with md_type = Mty_signature newsg} in
              let new_item =
                Sig_module(id, Mp_present, new_md, rs, priv, ment)
              in
              return_payload ~ghosts ~replace_by:(Some new_item)
                path ~paths ~late_typedtree
        end
    | _ -> None

  (* Entry point for merging *)
  let merge ~patch ~destructive env sg loc lid =
    let initial_env = env in
    let names = Longident.flatten lid.txt in
    merge_signature ~patch ~destructive initial_env env sg names loc lid

  (* merge functions *)

  (** Type constraint [sg with type lid = sdecl]

      - [sdecl] is a parse tree, it will be translated into a typed tree [tdecl]
      at the point of the constrained item (at [lid]), and returned via the
      [late_typedtree] mechanism. It is then returned along the merged
      signature *)
  let merge_type ~destructive env loc sg lid sdecl =
    let patch item s sig_env sg_for_env ~ghosts =
      match item, sdecl.ptype_kind with
      | Sig_type(id, decl, rs, priv), Ptype_abstract
        when Ident.name id = s && Typedecl.is_fixed_type sdecl ->
          let decl_row =
            let arity = List.length sdecl.ptype_params in
            { type_params =
                (* jkind any is fine on the params because they get thrown away
                  below *)
                List.map
                  (fun _ ->
                     Btype.newgenvar (Jkind.Builtin.any ~why:Dummy_jkind))
                  sdecl.ptype_params;
              type_arity = arity;
              type_kind = Type_abstract Definition;
              type_jkind =
                Jkind.Builtin.value ~why:(Unknown "merge_constraint");
              type_ikind = Types.ikinds_todo "merge constraint temporary";
              type_private = Private;
              type_manifest = None;
              type_variance =
                List.map
                  (fun (_, (v, i)) ->
                     let (c, n) =
                       match v with
                       | Covariant -> true, false
                       | Contravariant -> false, true
                       | NoVariance -> false, false
                       | Bivariant -> true, true
                     in
                     make_variance (not n) (not c) (i = Injective)
                  )
                  sdecl.ptype_params;
              type_separability =
                Types.Separability.default_signature ~arity;
              type_loc = sdecl.ptype_loc;
              type_is_newtype = false;
              type_expansion_scope = Btype.lowest_level;
              type_attributes = [];
              type_unboxed_default = false;
              type_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
              type_unboxed_version = None;
            }
          and id_row = Ident.create_local (s^"#row") in
          let initial_env =
            Env.add_type ~check:false id_row decl_row env
          in
          let sig_env = Env.add_signature sg_for_env sig_env in
          let tdecl =
            Typedecl.transl_with_constraint id ~fixed_row_path:(Pident id_row)
              ~sig_env ~sig_decl:decl ~outer_env:initial_env sdecl in
          let newdecl = tdecl.typ_type in
          let before_ghosts, row_id, after_ghosts = split_row_id s ghosts in
          check_type_decl sig_env sg_for_env sdecl.ptype_loc
            id row_id newdecl decl;
          let decl_row = {decl_row with type_params = newdecl.type_params} in
          let rs' = if rs = Trec_first then Trec_not else rs in
          let ghosts =
            List.rev_append before_ghosts
              (Sig_type(id_row, decl_row, rs', priv)::after_ghosts)
          in
          let path = Pident id in
          return_payload ~ghosts ~late_typedtree:tdecl
            ~replace_by:(Some (Sig_type(id, newdecl, rs, priv))) path

      | Sig_type(id, sig_decl, rs, priv), _
        when Ident.name id = s ->
          let sig_env = Env.add_signature sg_for_env sig_env in
          let tdecl =
            Typedecl.transl_with_constraint id
              ~sig_env ~sig_decl ~outer_env:env sdecl in
          let newdecl = tdecl.typ_type in
          let newloc = sdecl.ptype_loc in
          let before_ghosts, row_id, after_ghosts = split_row_id s ghosts in
          let ghosts = List.rev_append before_ghosts after_ghosts in
          check_type_decl sig_env sg_for_env newloc
            id row_id newdecl sig_decl;
          let path = Pident id in
          let item_opt =
            if not destructive then (Some(Sig_type(id, newdecl, rs, priv)))
            else None
          in
          return_payload ~ghosts ~late_typedtree:tdecl ~replace_by:item_opt path

      | _ -> None
    in
    (* Merging *)
    let path, paths, tdecl, sg = merge ~patch ~destructive env sg loc lid in
    (* Post processing *)
    let replace =
      if destructive then
        match type_decl_is_alias sdecl with
        | Some lid ->
            (* if the type is an alias of [lid], replace by the definition *)
            let replacement, _ =
              try Env.find_type_by_name lid.txt env
              with Not_found -> assert false
            in
            fun s path -> Subst.Unsafe.add_type_path path replacement s
        | None ->
            (* if the type is not an alias, try to inline it *)
            let body = Option.get tdecl.typ_type.type_manifest in
            let params = tdecl.typ_type.type_params in
            if params_are_constrained params then
              Error.log_and_raise loc env With_cannot_remove_constrained_type;
            fun s path ->
              Subst.Unsafe.add_type_function path ~params ~body s
      else
        fun s _ -> s
    in
    let sg =
      post_process ~approx:false ~destructive loc lid env paths sg replace in
    (tdecl, (path, lid, sg))

  (** Approximated type constraint [sg with type lid = _]

      This function is separated from [merge_type] as its logic is much more
      restricted (it does not need the right-hand side declaration).

      - For destructive constraints, the field is removed to prevent incorrect
      shadowing in the approximated signature.

      - For non-destructive constraints, the normal merging infrastructure is
      still used with an no-op identity patch. It is done to catch ill-formed
      constraints on non-existing fields early, during the approximation phase
      (rather than during signature typechecking) *)
  let merge_type_approx ~destructive env loc sg lid =
    let patch item s _sig_env _sg_for_env ~ghosts =
      match item with
      | Sig_type(id, _, _, _) when Ident.name id = s ->
         let item_opt =
           if destructive then None
           else
             (* An identity patch is applied *)
             Some (item)
         in
         return ~ghosts ~replace_by:item_opt (Pident id)
      | _ -> None
    in
    (* Merging *)
    let _, paths, _, sg = merge ~patch ~destructive env sg loc lid in
    (* Post processing *)
    let replace = fun s _path -> s in
    post_process ~approx:true ~destructive loc lid env paths sg replace


  (** Module constraint [sg with module lid = path]

      - [md'] is the module type of the module at [path], used for equivalence
      checks

      - [~approx] is used to disable equivalence checking when merging inside
      recursive module definitions
  *)
  let merge_module ?(approx=false) ~destructive env loc sg lid
      (md': Types.module_declaration) path remove_aliases =
    let patch item s sig_env sg_for_env ~ghosts =
      match item with
      | Sig_module(id, pres, md, rs, priv, ment) when Ident.name id = s ->
          let sig_env = Env.add_signature sg_for_env sig_env in
          let real_path = Pident id in
          if destructive then
            let aliasable = not (Env.is_functor_arg path sig_env) in
            (* Inclusion check with the strengthened definition *)
            let _ = if (not approx) then
               ignore (Includemod.strengthened_module_decl ~loc ~mark:true
                         ~aliasable sig_env ~mmodes:All md' path md)
            in
            return ~ghosts ~replace_by:None real_path
          else
            let mty = md'.md_type in
            let mty = Mtype.scrape_for_type_of ~remove_aliases sig_env mty in
            let mty =
              remove_modality_and_zero_alloc_variables_mty sig_env
                ~zap_modality:Mode.Modality.zap_to_id mty
            in
            assert (Modality.is_undefined md'.md_modalities);
            let modalities = Modality.(Const.id |> of_const) in
            let md'' = { md' with md_type = mty; md_modalities = modalities} in
            let newmd =
              Mtype.strengthen_decl ~aliasable:false md'' path in
            (* Inclusion check with the original signature *)
            let _ = if (not approx) then
               ignore (Includemod.modtypes ~mark:true ~loc sig_env
                         ~modes:All newmd.md_type md.md_type) in
            return ~ghosts
              ~replace_by:(Some(Sig_module(id, pres, newmd, rs, priv, ment)))
              real_path
      | _ -> None
    in
    let real_path,paths,_,sg = merge ~patch ~destructive env sg loc lid in
    if destructive && not approx then
      check_destructive_module_substitution ~loc ~lid env paths path sg;
    let replace s p = Subst.Unsafe.add_module_path p path s in
    let sg =
      post_process ~approx ~destructive loc lid env paths sg replace in
    real_path, lid, sg

  (** Module type constraint [sg with module type lid = mty]

      - [~approx] is used to disable equivalence checking when merging module
      types inside recursive module definitions
  *)
  let merge_modtype ?(approx=false) ~destructive env loc sg lid mty =
    let patch item s sig_env sg_for_env ~ghosts = match item with
      | Sig_modtype(id, mtd, priv)
        when Ident.name id = s ->
          (* Check for equivalence if the previous module type was not
             abstract. In approximation mode, the check is ignored *)
          let () = match mtd.mtd_type, approx with
            | Some previous_mty, false ->
                let sig_env = Env.add_signature sg_for_env sig_env in
                Includemod.check_modtype_equiv ~loc sig_env id previous_mty mty
            | _, _ -> ()
          in
          (* Create replacement item *)
          let new_item =
            if destructive then None
            else
              let mtd': modtype_declaration = {
                mtd_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
                mtd_type = Some mty;
                mtd_attributes = [];
                mtd_loc = loc; }
              in Some(Sig_modtype(id, mtd', priv))
          in
          let path = Pident id in
          return ~ghosts ~replace_by:new_item path
      | _ -> None
    in
    let path,paths,_,sg = merge ~patch ~destructive env sg loc lid in
    let replace s p = Subst.Unsafe.add_modtype_path p mty s in
    let sg = post_process ~approx ~destructive loc lid env paths sg replace in
    path, lid, sg

  (** Type constraints inside a first class module type [(module sg with type
      lid = cty)] *)
  let merge_package env loc sg lid cty =
    let patch item s sig_env sg_for_env ~ghosts = match item with
      | Sig_type(id, sig_decl, rs, priv)
        when Ident.name id = s ->
          begin match sig_decl.type_manifest with
          | None -> ()
          | Some ty ->
              Error.log_and_raise loc sig_env
                (With_package_manifest (lid.txt, ty))
          end;
          let tdecl =
            Typedecl.transl_package_constraint ~loc cty.ctyp_type
          in
          (* Here we constrain the jkind of "with type" manifest by the jkind
             from the declaration from the original signature. Note that this is
             also checked in [check_type_decl], but there it is check, not
             constrain, which we need here to deal with type variables in
             package constraints (see tests in
             [typing-modules/package_constraint.ml]). Because the check is
             repeated later -- and with better handling for errors -- we just
             drop any error here. *)
          ignore
            (* CR layouts v2.8: Does this type_jkind need to be instantiated?
               Internal ticket 5095. *)
            (Ctype.constrain_decl_jkind env tdecl sig_decl.type_jkind);
          check_type_decl sig_env sg_for_env loc id None tdecl sig_decl;
          let reason = "package constraint removal" in
          let tdecl =
            { tdecl with
              type_manifest = None;
              type_ikind = Types.ikinds_todo reason
            }
          in
          let path = Pident id in
          return ~ghosts ~replace_by:(Some(Sig_type(id, tdecl, rs, priv))) path
      | _ -> None
    in
    let _, _, _, sg = merge ~patch ~destructive:false env sg loc lid in
    sg

  (** Jkind constraint [sg with kind_ lid = pjka]. As with [merge_type], we
      use the more complicated [return_payload] (rather then [return]) because
      we want to get out the computed declaration for the purpose of building
      the subst for post-processing. *)
  let merge_jkind ~destructive env loc sg lid
        (sdecl : Parsetree.jkind_declaration) =
    let patch item s sig_env sg_for_env ~ghosts =
      match item with
      | Sig_jkind(id, orig_decl, vis) when Ident.name id = s ->
          let sig_env = Env.add_signature sg_for_env sig_env in
          let jdecl =
            Typedecl.transl_jkind_constraint id env orig_decl sdecl
          in
          let new_decl = jdecl.jkind_jkind in
          check_jkind_decl sig_env sdecl.pjkind_loc id ~orig_decl ~new_decl;
          let path = Pident id in
          let item_opt =
            if destructive
            then None
            else Some (Sig_jkind(id, new_decl, vis))
          in
          return_payload ~ghosts ~late_typedtree:jdecl ~replace_by:item_opt path
      | _ -> None
    in
    let path, paths, jkd, sg = merge ~patch ~destructive env sg loc lid in
    let manifest =
      match jkd.jkind_jkind.jkind_manifest with
      | None -> Misc.fatal_error "Typemod.merge_jkind: no manifest"
      | Some jk -> jk
    in
    let replace =
      if destructive then
        match kind_decl_is_alias sdecl with
        | Some lid ->
          (* if the kind is an alias of [lid], replace by the definition *)
          let replacement, _ =
            try Env.find_jkind_by_name lid.txt env
            with Not_found -> assert false
          in
          fun s path -> Subst.Unsafe.add_jkind_path path replacement s
        | None ->
          fun s path -> Subst.Unsafe.add_jkind path manifest s
      else
        fun s _ -> s
    in
    let sg =
      post_process ~approx:false ~destructive loc lid env paths sg replace
    in
    jkd, (path, lid, sg)

  (** Approximated kind constraint [sg with kind_ lid = _].  As with
      [merge_type] vs [merge_type_approx], we put this in its own function
      rather than making an ~approx parameter because it is doing something much
      simpler (it does not need the right-hand side declaration). *)
  let merge_jkind_approx ~destructive env loc sg lid =
    let patch item s _sig_env _sg_for_env ~ghosts =
      match item with
      | Sig_jkind(id, _, _) when Ident.name id = s ->
         let item_opt =
           if destructive then None
           else
             (* An identity patch is applied *)
             Some (item)
         in
         return ~ghosts ~replace_by:item_opt (Pident id)
      | _ -> None
    in
    (* Merging *)
    let _, paths, _, sg = merge ~patch ~destructive env sg loc lid in
    (* Post processing *)
    let replace = fun s _path -> s in
    post_process ~approx:true ~destructive loc lid env paths sg replace

  let check_package_with_type_constraints loc env mty constraints =
    let sg = extract_sig env loc mty in
    let sg =
      List.fold_left
        (fun sg (lid, cty) ->
           merge_package env loc sg lid cty)
        sg constraints
    in
    let scope = Ctype.create_scope () in
    Mtype.freshen ~scope (Mty_signature sg)

  let () =
    Typetexp.check_package_with_type_constraints :=
      check_package_with_type_constraints

  (* Helper for handling constraints on signatures: destructive constraints,
     written with ":=", actually remove the field from the signature, whereas
     non-destructive constraints just update the field. *)
  let is_destructive constr =
    match constr with
    | Pwith_typesubst _
      | Pwith_modtypesubst _
      | Pwith_modsubst _
      | Pwith_jkindsubst _ -> true
    | Pwith_module _
      | Pwith_type _
      | Pwith_modtype _
      | Pwith_jkind _ -> false

end

(* Add recursion flags on declarations arising from a mutually recursive
   block. *)

let map_rec fn decls rem =
  match decls with
  | [] -> rem
  | d1 :: dl -> fn Trec_first d1 :: map_end (fn Trec_next) dl rem

let map_rec_type ~rec_flag fn decls rem =
  match decls with
  | [] -> rem
  | d1 :: dl ->
      let first =
        match rec_flag with
        | Recursive -> Trec_first
        | Nonrecursive -> Trec_not
      in
      fn first d1 :: map_end (fn Trec_next) dl rem

let rec map_rec_type_with_row_types ~rec_flag fn decls =
  match decls with
  | [] -> []
  | d1 :: dl ->
      if Btype.is_row_name (Ident.name d1.typ_id) then
        fn Trec_not d1 :: map_rec_type_with_row_types ~rec_flag fn dl
      else
        map_rec_type ~rec_flag fn decls []

(* Add type extension flags to extension constructors *)
let map_ext fn exts =
  match exts with
  | [] -> []
  | d1 :: dl -> fn Text_first d1 :: List.map (fn Text_next) dl

let rec apply_modalities_signature ~recursive env modalities sg =
  let open Mode.Modality in
  let env = Env.add_signature sg env in
  let concat_modalities m =
    Const.concat ~then_:(to_const_exn m) modalities
  in
  List.map (function
  | Sig_value (id, vd, vis) ->
      let val_modalities = concat_modalities vd.val_modalities in
      let vd = {vd with val_modalities = of_const val_modalities} in
      Sig_value (id, vd, vis)
  | Sig_module (id, pres, md, rec_, vis, ment) when recursive ->
      let md_modalities = concat_modalities md.md_modalities in
      let md_type, md_modalities =
        apply_modalities_module_type env md_modalities md.md_type
      in
      let md = {md with md_type; md_modalities = of_const md_modalities} in
      Sig_module (id, pres, md, rec_, vis, ment)
  | item -> item
  ) sg

and apply_modalities_module_type env modalities = function
  | Mty_ident p ->
      let mtd = Env.find_modtype p env in
      begin match mtd.mtd_type with
      | None -> Mty_ident p, modalities
      | Some mty -> apply_modalities_module_type env modalities mty
      end
  | Mty_strengthen (mty, p, alias) ->
      let mty', modalities' =
        apply_modalities_module_type env modalities mty
      in
      Mty_strengthen (mty', p, alias), modalities'
  | Mty_signature sg ->
      let sg = apply_modalities_signature ~recursive:true env modalities sg in
      Mty_signature sg, Mode.Modality.Const.id
  | (Mty_functor _ | Mty_alias _) as mty  -> mty, modalities

let transl_modalities ?(default_modalities = Mode.Modality.Const.id)
    ?(allow_redundant_staticity = false) modalities =
  match modalities with
  | [] -> { moda_modalities = default_modalities; moda_desc = [] }
  | _ :: _ ->
    Typemode.transl_modalities_with_default
      ~allow_redundant_staticity
      ~default:default_modalities ~maturity:Stable modalities

let apply_pmd_modalities env modalities mty =
  (*
  Workaround for pmd_modalities

  Let [f] be the mapping representing [pmd_modalities].

  In the future with proper modal modules, let [m] be the mode of the enclosing
  structure. This module will be of mode [f m], and a value inside the module
  will of mode [g (f m)] where [g] is the modalities on the value. Note that [m]
  itself is of the form [f0 (f1 .. (fn legacy))] where [legacy] is the mode of
  the file-level structure, and [fi] is the sequence of [pmd_modalities] that
  corresponds to the enclosing structure nested inside layers of structures.
  Therefore, the aforementioned value will be of mode
  [g (f (f0 (f1 .. (fn legacy))))].

  Currently, all modules are legacy. To simulate the above effect, we apply each
  [pmd_modalities] of a structure deeply to all [val_modalities] in that
  structure.

  For functors and aliases, we keep the modalities on [md_modalities] so they
  are applied when the functor is accessed.
  *)
  match Mode.Modality.Const.is_id modalities.moda_modalities with
  | true -> mty, modalities
  | false ->
    let mty, moda_modalities =
      apply_modalities_module_type env modalities.moda_modalities mty
    in
    mty, { modalities with moda_modalities }

(** We distinguish template functors based on the annotation on their parameter.
    Applicative functors are template functors ([Static]) if their parameter
    is annotated [@ static], while generative functors are never templates.

    Returned hints may be used to constrain the mode of the functor and result:
    non-template functors are always [dynamic] and have [dynamic] results.

    Note that the hints can only be used in lower bounds. Hence, they are
    only non-trivial if the bound is [dynamic], like the hint acknowledges.  *)
let transl_functor_staticity_of_parameter
  : Parsetree.functor_parameter ->
    Staticity.Const.t *
    funct_hint:Allowance.left_only Allowance.neg Hint.const *
    res_hint:Allowance.left_only Allowance.neg Hint.const =
  function
  | Unit ->
    Dynamic,
    ~funct_hint:(Mode_hint.Always_dynamic Generative_functor),
    ~res_hint:(Mode_hint.Always_dynamic Generative_functor_application)
  | Named (_, _, marg) ->
    let { mode_modes } = Typemode.transl_mode_with_locality marg in
    (With_locality.Const.split mode_modes).monadic.staticity,
    ~funct_hint:(Mode_hint.Always_dynamic Non_template_functor),
    ~res_hint:(Mode_hint.Always_dynamic Non_template_functor_application)


(* Auxiliary for translating recursively-defined module types.
   Return a module type that approximates the shape of the given module
   type AST.  Retain only module, type, and module type
   components of signatures.  For types, retain only their arity,
   making them abstract otherwise. *)

let rec approx_modtype env smty =
  match smty.pmty_desc with
    Pmty_ident lid ->
      let path =
        Env.lookup_modtype_path ~use:false ~loc:smty.pmty_loc lid.txt env
      in
      Mty_ident path
  | Pmty_alias lid ->
      let path, _ =
        Env.lookup_module_path ~use:false ~load:false
          ~loc:smty.pmty_loc lid.txt env
      in
      Mty_alias(path)
  | Pmty_signature ssg ->
      Mty_signature(approx_sig env ssg)
  | Pmty_functor(param, sres, mres) ->
      (* Since we are only approximating the structure of the module types,
         we do not incorporate mode constraints from the functor's staticity. *)
      let staticity, ~funct_hint:_, ~res_hint:_ =
        transl_functor_staticity_of_parameter param
      in
      let purity : Functor_purity.t =
        match param with
        | Named _
          when List.exists is_pure_attr smty.pmty_attributes -> Pure_marked
        | Named _ | Unit -> Impure
      in
      let sres =
        match purity with
        | Pure_marked -> mark_chain_pure mark_mty_pure sres
        | Pure_inferred | Impure -> sres
      in
      let (param, newenv) =
        match param with
        | Unit -> Types.Unit, env
        | Named (param, sarg, marg) ->
          let {mode_modes = marg} = Typemode.transl_mode_with_locality marg in
          let marg = With_locality.of_const marg in
          let arg = approx_modtype env sarg in
          match param.txt with
          | None -> Types.Named (None, arg, marg), env
          | Some name ->
            let rarg = Mtype.scrape_for_functor_arg env arg in
            let mode = with_locality_as_regionality marg in
            let scope = Ctype.create_scope () in
            let (id, newenv) =
              Env.enter_module ~scope ~arg:true name Mp_present rarg ~mode env
            in
            Types.Named (Some id, arg, marg), newenv
      in
      let res = approx_modtype newenv sres in
      let {mode_modes = mres} = Typemode.transl_mode_with_locality mres in
      let mres = With_locality.of_const mres in
      Mty_functor(param, res, mres, Functor_kind.make staticity purity)
  | Pmty_with(sbody, constraints) ->
      (* the module type body is approximated and resolved to a signature.*)
      let approx_body = approx_modtype env sbody in
      let initial_sig = extract_sig env sbody.pmty_loc approx_body in
      (* then, the constraints are approximated and merged, instead of merged
         and approximated. For (1) type constraints, (2) module constraints and
         (3) module type constraints replacing an abstract module type, it
         should be equivalent.

         However, for module type constraints replacing a concrete module type,
         approximating the constraint and the body before merging can interact
         with the equivalence check that is done between the constraint and the
         original definition. As approximation only tries to build a skeleton of
         non-recursive module types that can be used as an under-approximation
         of the name-spaces for the typechecking phase, the equivalence check is
         disabled, allowing for ill-formed constraints to be merged. It is
         should be harmless, because the ill-formedness is caught when
         re-typechecking the module types (with the approximation in the
         environment).  *)
      Mty_signature (List.fold_left
                       (approx_constraint env) initial_sig constraints)
  | Pmty_typeof smod ->
      let (_, mty) = !type_module_type_of_fwd env smod in
      mty
  | Pmty_extension ext ->
      raise (Error_forward (Builtin_attributes.error_of_extension ext))
  | Pmty_strengthen (smty, mod_id) ->
      let mty = approx_modtype env smty in
      let path, _ =
        (* CR-someday: potentially improve error message for strengthening with
           a mutually recursive module. *)
        Env.lookup_module_path ~use:false ~load:false
          ~loc:mod_id.loc mod_id.txt env
      in
      let aliasable = (not (Env.is_functor_arg path env)) in
      Mty_strengthen (mty, path, Aliasability.aliasable aliasable)

and approx_module_declaration env pmd =
  {
    Types.md_type = approx_modtype env pmd.pmd_type;
    md_modalities = Mode.Modality.(Const.id |> of_const);
    md_attributes = pmd.pmd_attributes;
    md_loc = pmd.pmd_loc;
    md_uid = Uid.internal_not_actually_unique;
  }

and approx_sig env {psg_items; _} = approx_sig_items env psg_items

and approx_sig_items env ssg=
  match ssg with
    [] -> []
  | item :: srem ->
      match item.psig_desc with
      | Psig_type (rec_flag, sdecls) ->
          let decls = Typedecl.approx_type_decl env sdecls in
          let rem = approx_sig_items env srem in
          map_rec_type ~rec_flag
            (fun rs (id, info) -> Sig_type(id, info, rs, Exported)) decls rem
      | Psig_typesubst _ -> approx_sig_items env srem
      | Psig_module { pmd_name = { txt = None; _ }; _ } ->
          approx_sig_items env srem
      | Psig_module pmd ->
          let scope = Ctype.create_scope () in
          let md = approx_module_declaration env pmd in
          let pres =
            match md.Types.md_type with
            | Mty_alias _ -> Mp_absent
            | _ -> Mp_present
          in
          (* Assume the enclosing structure is legacy, for backward
              compatibility *)
          let id, newenv =
            Env.enter_module_declaration ~scope (Option.get pmd.pmd_name.txt)
              pres md ~mode:With_regionality.legacy env
          in
          Sig_module(id, pres, md, Trec_not, Exported, Mentionable)
          :: approx_sig_items newenv srem
      | Psig_modsubst pms ->
          let scope = Ctype.create_scope () in
          let _, md, _ =
            Env.lookup_module ~use:false ~loc:pms.pms_manifest.loc
               pms.pms_manifest.txt env
          in
          let pres =
            match md.Types.md_type with
            | Mty_alias _ -> Mp_absent
            | _ -> Mp_present
          in
          (* Assume the enclosing structure is legacy, for backward
              compatibility *)
          let _, newenv =
            Env.enter_module_declaration ~scope pms.pms_name.txt pres md env
              ~mode:With_regionality.legacy
          in
          approx_sig_items newenv srem
      | Psig_recmodule sdecls ->
          let scope = Ctype.create_scope () in
          let decls =
            List.filter_map
              (fun pmd ->
                 Option.map (fun name ->
                   Ident.create_scoped ~scope name,
                   approx_module_declaration env pmd
                 ) pmd.pmd_name.txt
              )
              sdecls
          in
          let newenv =
            List.fold_left
              (fun env (id, md) -> Env.add_module_declaration ~check:false
                  ~ment:Mentionable id Mp_present md
                  ~mode:(With_regionality.min) env)
              env decls
          in
          map_rec
            (fun rs (id, md) ->
               Sig_module(id, Mp_present, md, rs, Exported, Mentionable))
            decls
            (approx_sig_items newenv srem)
      | Psig_modtype d ->
          let info = approx_modtype_info env d in
          let scope = Ctype.create_scope () in
          let (id, newenv) =
            Env.enter_modtype ~scope d.pmtd_name.txt info env
          in
          Sig_modtype(id, info, Exported) :: approx_sig_items newenv srem
      | Psig_modtypesubst d ->
          let info = approx_modtype_info env d in
          let scope = Ctype.create_scope () in
          let (_id, newenv) =
            Env.enter_modtype ~scope d.pmtd_name.txt info env
          in
          approx_sig_items newenv srem
      | Psig_open sod ->
          let _, env = type_open_descr env sod in
          approx_sig_items env srem
      | Psig_include ({pincl_loc=loc; pincl_mod=mod_; pincl_kind=kind;
          pincl_attributes=attrs}, moda) ->
          begin match kind with
          | Functor ->
              Language_extension.assert_enabled ~loc Include_functor ();
              Error.log_and_raise loc env Recursive_include_functor
          | Structure ->
              let mty = approx_modtype env mod_ in
              let scope = Ctype.create_scope () in
              let sg = extract_sig env loc mty in
              let sg =
                match moda with
                | [] -> sg
                | _ ->
                  let {moda_modalities = modalities} =
                    transl_modalities moda
                  in
                  let recursive =
                    not @@ Builtin_attributes.has_attribute "no_recursive_modalities" attrs
                  in
                  apply_modalities_signature ~recursive env modalities sg
              in
              let sg, newenv = Env.enter_signature ~scope sg env in
              sg @ approx_sig_items newenv srem
          end
      | Psig_class sdecls | Psig_class_type sdecls ->
          let decls, env = Typeclass.approx_class_declarations env sdecls in
          let rem = approx_sig_items env srem in
          map_rec (fun rs decl ->
            let open Typeclass in [
              Sig_class_type(decl.clsty_ty_id, decl.clsty_ty_decl, rs,
                             Exported);
              Sig_type(decl.clsty_obj_id, decl.clsty_obj_abbr, rs, Exported);
            ]
          ) decls [rem]
          |> List.flatten
      | Psig_jkind sdecl ->
          let jkind_decl = Typedecl.approx_jkind_decl sdecl in
          let scope = Ctype.create_scope () in
          let (id, newenv) =
            Env.enter_jkind ~scope sdecl.pjkind_name.txt jkind_decl env
          in
          Sig_jkind(id, jkind_decl, Exported) :: approx_sig_items newenv srem
      | _ ->
          approx_sig_items env srem

and approx_modtype_info env sinfo =
  {
   mtd_type = Option.map (approx_modtype env) sinfo.pmtd_type;
   mtd_attributes = sinfo.pmtd_attributes;
   mtd_loc = sinfo.pmtd_loc;
   mtd_uid = Uid.internal_not_actually_unique;
 }

and approx_constraint env body constr =
  (* constraints are first approximated then merged, disabling all equivalence
     and wellformedness checks. Only ill-formed constraints where the field does
     not exists are caught at approximation phase, other errors (non-equivalent
     constraints) will be caught when typechecking the signatures (with the
     approximation in the environment). *)
  let destructive = Merge.is_destructive constr in
  match constr with
  | Pwith_type (l, decl)
  | Pwith_typesubst (l, decl) ->
     Merge.merge_type_approx ~destructive env decl.ptype_loc body l

  | Pwith_modtype (id, smty)
  | Pwith_modtypesubst (id, smty) ->
      let approx_smty = approx_modtype env smty in
      let _,_,sg = Merge.merge_modtype ~approx:true ~destructive
          env smty.pmty_loc body id approx_smty in
      sg
  | Pwith_module (id, lid)
  | Pwith_modsubst (id, lid) ->
      (* Lookup the module to make sure that it is not recursive.
         (GPR#1626) *)
      let path, approx_md, _ =
        Env.lookup_module ~use:false ~loc:lid.loc lid.txt env in
      let _,_,sg =
        Merge.merge_module ~approx:true ~destructive env
          lid.loc body id approx_md path false in
      sg

  | Pwith_jkind (l, kd)
  | Pwith_jkindsubst (l, kd) ->
     Merge.merge_jkind_approx ~destructive env kd.pjkind_loc body l


let approx_modtype env smty =
  Warnings.without_warnings
    (fun () -> approx_modtype env smty)

(* Auxiliaries for checking the validity of name shadowing in signatures and
   structures.
   If a shadowing is valid, we also record some information (its ident,
   location where it first appears, etc) about the item that gets shadowed. *)
module Signature_names : sig
  type t

 type shadowable =
    {
      self: Ident.t;
      group: Ident.t list;
      (** group includes the element itself and all elements
                that should be removed at the same time
      *)
      loc:Location.t;
    }

  type info = [
    | `Exported
    | `From_open
    | `Shadowable of shadowable
    | `Substituted_away of Subst.Unsafe.t
  ]

  val create : unit -> t

  val check_value     : ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_type      : ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_typext    : ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_module    : ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_modtype   : ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_class     : ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_class_type: ?info:info -> t -> Location.t -> Ident.t -> unit
  val check_jkind     : ?info:info -> t -> Location.t -> Ident.t -> unit

  val check_sig_item:
    ?info:info -> t -> Location.t -> Signature_group.rec_group -> unit

  val simplify: Env.t -> t -> Types.signature -> Types.signature
end = struct

  type shadowable =
    {
      self: Ident.t;
      group: Ident.t list;
      (** group includes the element itself and all elements
                that should be removed at the same time
      *)
      loc:Location.t;
    }

  type bound_info = [
    | `Exported
    | `Shadowable of shadowable
  ]

  type info = [
    | `From_open
    | `Substituted_away of Subst.Unsafe.t
    | bound_info
  ]

  type hide_reason =
    | From_open
    | Shadowed_by of Ident.t * Location.t

  type to_be_removed = {
    mutable subst: Subst.Unsafe.t;
    mutable hide: (Sig_component_kind.t * Location.t * hide_reason) Ident.Map.t;
  }

  type names_infos = (string, bound_info) Hashtbl.t

  type names = {
    values: names_infos;
    types: names_infos;
    modules: names_infos;
    modtypes: names_infos;
    typexts: names_infos;
    classes: names_infos;
    class_types: names_infos;
    jkinds: names_infos;
  }

  let new_names () = {
    values = Hashtbl.create 16;
    types = Hashtbl.create 16;
    modules = Hashtbl.create 16;
    modtypes = Hashtbl.create 16;
    typexts = Hashtbl.create 16;
    classes = Hashtbl.create 16;
    class_types = Hashtbl.create 16;
    jkinds = Hashtbl.create 16;
  }

  type t = {
    bound: names;
    to_be_removed: to_be_removed;
  }

  let create () = {
    bound = new_names ();
    to_be_removed = {
      subst = Subst.identity;
      hide = Ident.Map.empty;
    };
  }

  let table_for component names =
    let open Sig_component_kind in
    match component with
    | Value -> names.values
    | Type | Label | Unboxed_label | Constructor -> names.types
    | Module -> names.modules
    | Module_type -> names.modtypes
    | Extension_constructor -> names.typexts
    | Class -> names.classes
    | Class_type -> names.class_types
    | Jkind -> names.jkinds

  let check_unsafe_subst loc env: _ result -> _ = function
    | Ok x -> x
    | Error (Subst.Unsafe.Fcm_type_substituted_away (p,_)) ->
        Error.log_and_raise loc env (Non_packable_local_modtype_subst p)

  let check cl t loc id (info : info) =
    let to_be_removed = t.to_be_removed in
    match info with
    | `Substituted_away s ->
        let subst =
          check_unsafe_subst loc Env.empty @@
          Subst.Unsafe.compose s to_be_removed.subst
        in
        to_be_removed.subst <- subst;
    | `From_open ->
        to_be_removed.hide <-
          Ident.Map.add id (cl, loc, From_open) to_be_removed.hide
    | #bound_info as bound_info ->
        let tbl = table_for cl t.bound in
        let name = Ident.name id in
        match Hashtbl.find_opt tbl name with
        | None -> Hashtbl.add tbl name bound_info
        | Some (`Shadowable s) ->
            Hashtbl.replace tbl name bound_info;
            let reason = Shadowed_by (id, loc) in
            List.iter (fun shadowed_id ->
            to_be_removed.hide <-
              Ident.Map.add shadowed_id (cl, s.loc, reason)
                to_be_removed.hide
              ) s.group
        | Some `Exported ->
            Error.log_and_raise loc Env.empty (Repeated_name(cl, name))

  let check_value ?info t loc id =
    let info =
      match info with
      | Some i -> i
      | None -> `Shadowable {self=id; group=[id]; loc}
    in
    check Sig_component_kind.Value t loc id info
  let check_type ?(info=`Exported) t loc id =
    check Sig_component_kind.Type t loc id info
  let check_module ?(info=`Exported) t loc id =
    check Sig_component_kind.Module t loc id info
  let check_modtype ?(info=`Exported) t loc id =
    check Sig_component_kind.Module_type t loc id info
  let check_typext ?(info=`Exported) t loc id =
    check Sig_component_kind.Extension_constructor t loc id info
  let check_class ?(info=`Exported) t loc id =
    check Sig_component_kind.Class t loc id info
  let check_class_type ?(info=`Exported) t loc id =
    check Sig_component_kind.Class_type t loc id info
  let check_jkind ?(info=`Exported) t loc id =
    check Sig_component_kind.Jkind t loc id info

  let classify =
    let open Sig_component_kind in
    function
    | Sig_type(id, _, _, _) -> Type, id
    | Sig_module(id, _, _, _, _, _) -> Module, id
    | Sig_modtype(id, _, _) -> Module_type, id
    | Sig_typext(id, _, _, _) -> Extension_constructor, id
    | Sig_value (id, _, _) -> Value, id
    | Sig_class (id, _, _, _) -> Class, id
    | Sig_class_type (id, _, _, _) -> Class_type, id
    | Sig_jkind (id, _, _) -> Jkind, id

  let check_item ?info names loc kind id ids =
    let info =
      match info with
      | None -> `Shadowable {self=id; group=ids; loc}
      | Some i -> i
    in
    check kind names loc id info

  let check_sig_item ?info names loc (item:Signature_group.rec_group) =
    let check ?info names loc item =
      let all = List.map classify (Signature_group.flatten item) in
      let group = List.map snd all in
      List.iter (fun (kind,id) -> check_item ?info names loc kind id group)
        all
    in
    (* we can ignore x.pre_ghosts: they are eliminated by strengthening, and
       thus never appear in includes *)
     List.iter (check ?info names loc) (Signature_group.rec_items item.group)

  (* We usually require name uniqueness of signature components (e.g. types,
     modules, etc), however in some situation reusing the name is allowed: if
     the component is a value or an extension, or if the name is introduced by
     an include.
     When there are multiple specifications of a component with the same name,
     we try to keep only the last (rightmost) one, removing all references to
     the previous ones from the signature.
     If some reference cannot be removed, then we error out with
     [Cannot_hide_id].
  *)
  let simplify env t sg =
    let to_remove = t.to_be_removed in
    let ids_to_remove =
      Ident.Map.fold (fun id (kind,  _, _) lst ->
        if Sig_component_kind.can_appear_in_types kind then
          id :: lst
        else
          lst
      ) to_remove.hide []
    in
    let simplify_item (component: Types.signature_item) =
      let user_kind, user_id, user_loc =
        let open Sig_component_kind in
        match component with
        | Sig_value(id, v, _) -> Value, id, v.val_loc
        | Sig_type (id, td, _, _) -> Type, id, td.type_loc
        | Sig_typext (id, te, _, _) -> Extension_constructor, id, te.ext_loc
        | Sig_module (id, _, md, _, _, _) -> Module, id, md.md_loc
        | Sig_modtype (id, mtd, _) -> Module_type, id, mtd.mtd_loc
        | Sig_class (id, c, _, _) -> Class, id, c.cty_loc
        | Sig_class_type (id, ct, _, _) -> Class_type, id, ct.clty_loc
        | Sig_jkind (id, jkd, _) -> Jkind, id, jkd.jkind_loc
      in
      if Ident.Map.mem user_id to_remove.hide then
        None
      else begin
        let component =
          if to_remove.subst == Subst.identity then
            component
          else
            check_unsafe_subst user_loc env @@
            Subst.Unsafe.signature_item Keep to_remove.subst component
        in
        let component =
          match ids_to_remove with
          | [] -> component
          | ids ->
            try Mtype.nondep_sig_item env ids component with
            | Ctype.Nondep_cannot_erase removed_item_id ->
              let (removed_item_kind, removed_item_loc, reason) =
                Ident.Map.find removed_item_id to_remove.hide
              in
              let err_loc, hiding_error =
                match reason with
                | From_open ->
                  removed_item_loc,
                  Appears_in_signature {
                    opened_item_kind = removed_item_kind;
                    opened_item_id = removed_item_id;
                    user_id;
                    user_kind;
                    user_loc;
                  }
                | Shadowed_by (shadower_id, shadower_loc) ->
                  shadower_loc,
                  Illegal_shadowing {
                    shadowed_item_kind = removed_item_kind;
                    shadowed_item_id = removed_item_id;
                    shadowed_item_loc = removed_item_loc;
                    shadower_id;
                    user_id;
                    user_kind;
                    user_loc;
                  }
              in
              Error.log_and_raise err_loc env (Cannot_hide_id hiding_error)
        in
        Some component
      end
    in
    List.filter_map simplify_item sg
end

let has_remove_aliases_attribute attr =
  let remove_aliases =
    Attr_helper.get_no_payload_attribute "remove_aliases" attr
  in
  match remove_aliases with
  | None -> false
  | Some _ -> true

(* Check and translate a module type expression *)

let transl_modtype_longident loc env lid =
  Env.lookup_modtype_path ~loc lid env

let transl_module_alias loc env lid =
  let path, _ = Env.lookup_module_path ~load:false ~loc lid env in
  path

let mkmty desc typ env loc attrs =
  let mty = {
    mty_desc = desc;
    mty_type = typ;
    mty_loc = loc;
    mty_env = env;
    mty_attributes = attrs;
    } in
  Cmt_format.add_saved_type (Cmt_format.Partial_module_type mty);
  mty

let mksig desc env loc =
  let sg = { sig_desc = desc; sig_loc = loc; sig_env = env } in
  Cmt_format.add_saved_type (Cmt_format.Partial_signature_item sg);
  sg

(* let signature sg = List.map (fun item -> item.sig_type) sg *)

let rec transl_modtype ?(md_mode = With_regionality.Const.legacy) env smty =
  Builtin_attributes.warning_scope smty.pmty_attributes
    (fun () -> transl_modtype_aux md_mode env smty)

and transl_modtype_functor_arg env sarg =
  let mty = transl_modtype env sarg in
  {mty with mty_type = Mtype.scrape_for_functor_arg env mty.mty_type}

and transl_modtype_aux md_mode env smty =
  let loc = smty.pmty_loc in
  match smty.pmty_desc with
    Pmty_ident lid ->
      let path = transl_modtype_longident loc env lid.txt in
      mkmty (Tmty_ident (path, lid)) (Mty_ident path) env loc
        smty.pmty_attributes
  | Pmty_alias lid ->
      let path = transl_module_alias loc env lid.txt in
      mkmty (Tmty_alias (path, lid)) (Mty_alias path) env loc
        smty.pmty_attributes
  | Pmty_signature ssg ->
      Env.check_no_open_quotations loc env Env.Sig_qt;
      let sg = transl_signature ~md_mode env ssg in
      mkmty (Tmty_signature sg) (Mty_signature sg.sig_type) env loc
        smty.pmty_attributes
  | Pmty_functor(sarg_opt, sres, mres) ->
      let purity : Functor_purity.t =
        match sarg_opt with
        | Named _ when has_pure_attr smty.pmty_attributes -> Pure_marked
        | Named _ | Unit -> Impure
      in
      let sres =
        match purity with
        | Pure_marked -> mark_chain_pure mark_mty_pure sres
        | Pure_inferred | Impure -> sres
      in
      let tmres = Typemode.transl_mode_with_locality mres in
      let mres = tmres.mode_modes |> With_locality.of_const in
      (* Since we are translating a module type, and module types have no modes,
         there's no functor mode to constrain. *)
      let staticity, ~funct_hint:_, ~res_hint =
        transl_functor_staticity_of_parameter sarg_opt
      in
      Staticity.submode_err (loc, Functor_return)
        (Staticity.of_const ~hint:res_hint staticity)
        (With_locality.proj_monadic Staticity mres);
      let t_arg, ty_arg, newenv =
        match sarg_opt with
        | Unit -> Unit, Types.Unit, env
        | Named (param, sarg, marg) ->
          let tmarg = Typemode.transl_mode_with_locality marg in
          let marg = With_locality.of_const tmarg.mode_modes in
          let mode = marg |> with_locality_as_regionality in
          let arg = transl_modtype_functor_arg env sarg in
          let (id, newenv) =
            match param.txt with
            | None -> None, env
            | Some name ->
              let scope = Ctype.create_scope () in
              let id, newenv =
                let arg_md =
                  { md_type = arg.mty_type;
                    md_modalities = Mode.Modality.undefined;
                    md_attributes = [];
                    md_loc = param.loc;
                    md_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
                  }
                in
                Env.enter_module_declaration ~scope ~arg:true name Mp_present
                  arg_md ~mode env
              in
              Some id, newenv
          in
          Named (id, param, arg, tmarg), Types.Named (id, arg.mty_type, marg),
          newenv
      in
      let res = transl_modtype newenv sres in
      let kind = Functor_kind.make staticity purity in
      let res_type =
        match sarg_opt with
        | Named _ -> clean_impure_functor_result ~loc newenv kind res.mty_type
        | Unit -> res.mty_type
      in
      mkmty (Tmty_functor (t_arg, res, tmres))
        (Mty_functor(ty_arg, res_type, mres, kind)) env loc
        smty.pmty_attributes
  | Pmty_with(sbody, constraints) ->
      let body = transl_modtype env sbody in
      let init_sg = extract_sig env sbody.pmty_loc body.mty_type in
      let remove_aliases = has_remove_aliases_attribute smty.pmty_attributes in
      let (rev_tcstrs, final_sg) =
        List.fold_left (transl_with ~loc:smty.pmty_loc env remove_aliases)
        ([],init_sg) constraints in
      let scope = Ctype.create_scope () in
      mkmty (Tmty_with ( body, List.rev rev_tcstrs))
        (Mtype.freshen ~scope (Mty_signature final_sg)) env loc
        smty.pmty_attributes
  | Pmty_typeof smod ->
      let env = Env.in_signature false env in
      let tmty, mty = !type_module_type_of_fwd env smod in
      mkmty (Tmty_typeof tmty) mty env loc smty.pmty_attributes
  | Pmty_extension ext ->
      raise (Error_forward (Builtin_attributes.error_of_extension ext))
  | Pmty_strengthen (mty, mod_id) ->
      Language_extension.assert_enabled ~loc:smty.pmty_loc
        Module_strengthening ();
      let tmty = transl_modtype_aux md_mode env mty in
      let path, md, _ =
        Env.lookup_module ~use:false ~loc:mod_id.loc mod_id.txt env
      in
      let aliasable = not (Env.is_functor_arg path env) in
      try
        ignore
          (Includemod.modtypes ~loc env ~modes:All
            ~mark:true md.md_type tmty.mty_type);
        mkmty
          (Tmty_strengthen (tmty, path, mod_id))
          (Mty_strengthen
            (tmty.mty_type, path, Aliasability.aliasable aliasable))
          env
          loc
          []
      with Includemod.Error explanation ->
        Error.log_and_raise loc env
          (Strengthening_mismatch (mod_id.txt, explanation));

and transl_with ~loc env remove_aliases (rev_tcstrs, sg) constr =
  let destructive = Merge.is_destructive constr in
  let constr, (path, lid, sg) = match constr with
    | Pwith_type (l, decl)
    | Pwith_typesubst (l, decl) ->
        let tdecl, merge_res =
          Merge.merge_type ~destructive env loc sg l decl
        in
        let constr = if destructive then
            (Twith_typesubst tdecl)
          else
            (Twith_type tdecl)
        in
        (constr, merge_res)

    | Pwith_module (l, l')
    | Pwith_modsubst (l,l') ->
        let path, md, _ = Env.lookup_module ~loc l'.txt env in
        let constr = if destructive then
            (Twith_modsubst (path, l'))
          else
            (Twith_module (path, l'))
        in
        (constr,
         Merge.merge_module ~destructive env loc sg l md path remove_aliases)

    | Pwith_modtype (l,smty)
    | Pwith_modtypesubst (l,smty) ->
        let tmty = transl_modtype env smty in
        let constr = if destructive then
            (Twith_modtypesubst tmty)
          else
            (Twith_modtype tmty)
        in
        (constr, Merge.merge_modtype ~destructive env loc sg l tmty.mty_type)

    | Pwith_jkind (l, sjd)
    | Pwith_jkindsubst (l, sjd) ->
        let jd, merge_res =
          Merge.merge_jkind ~destructive env loc sg l sjd
        in
        let constr = if destructive then
            (Twith_jkindsubst jd)
          else
            (Twith_jkind jd)
        in
        (constr, merge_res)
  in
  ((path, lid, constr) :: rev_tcstrs, sg)

and add_implicit_jkinds env attrs =
  let register_default env (var_name, jkind_annot) =
    let context = Jkind.History.Implicit_jkind var_name in
    Env.add_implicit_jkind
      ~loc:jkind_annot.pjka_loc var_name
      (Jkind.of_annotation ~context env jkind_annot) env
  in
  List.fold_left register_default env attrs

and transl_signature ?(interface_toplevel = false) ~md_mode env
      {psg_items; psg_modalities; psg_loc} =
  let names = Signature_names.create () in
  (* -pure-functor-args: checks of [module X := P] items, to run on the
     signature before [X] is substituted away. *)
  let modsubst_checks = ref [] in

  let sig_modalities =
    transl_modalities ~allow_redundant_staticity:interface_toplevel
      psg_modalities
  in

  let transl_include ~loc env sig_acc sincl modalities =
    let smty = sincl.pincl_mod in
    let modalities =
      transl_modalities
        ~default_modalities:sig_modalities.moda_modalities
        modalities
    in
    let tmty =
      Builtin_attributes.warning_scope sincl.pincl_attributes
        (fun () ->
          transl_modtype
            ~md_mode:(Mode.Modality.Const.apply_const
              modalities.moda_modalities md_mode)
            env smty)
    in
    let mty = tmty.mty_type in
    let scope = Ctype.create_scope () in
    let md_mode = With_regionality.of_const md_mode in
    let incl_kind, sg =
      match sincl.pincl_kind with
      | Functor ->
        Language_extension.assert_enabled ~loc Include_functor ();
        let funct_mode = With_regionality.disallow_right With_regionality.max in
        let sg, mode, incl_kind, _kind =
          extract_sig_functor_open false env smty.pmty_loc mty sig_acc
            md_mode ~funct_mode ~input_repr:(fun _ -> ())
        in
        let zap_modality =
          Ctype.zap_modalities_to_floor_if_modes_enabled_at Stable
        in
        let sg =
          sg
          |> rebase_modalities_sg ~loc:smty.pmty_loc ~loc_md:psg_loc
              ~md_mode ~mode
          |> remove_modality_and_zero_alloc_variables_sg env ~zap_modality
        in
        incl_kind, sg
      | Structure ->
        Tincl_structure, extract_sig env smty.pmty_loc mty
    in
    let recursive =
      not @@ Builtin_attributes.has_attribute "no_recursive_modalities"
        sincl.pincl_attributes
    in
    let sg =
      match Mode.Modality.Const.is_id modalities.moda_modalities with
      | true -> sg
      | false ->
        apply_modalities_signature ~recursive env modalities.moda_modalities sg
    in
    let sg, newenv = Env.enter_signature ~scope sg ~mode:md_mode env in
    Signature_group.iter
      (Signature_names.check_sig_item names loc)
      sg;
    let incl =
      { incl_mod = tmty;
        incl_type = sg;
        incl_repr = ();
        incl_kind;
        incl_attributes = sincl.pincl_attributes;
        incl_loc = sincl.pincl_loc;
      }
    in
    mksig (Tsig_include (incl, modalities)) env loc, sg, newenv
  in

  let transl_sig_item env sig_acc item =
    let item = mark_pure_signature_item item in
    let loc = item.psig_loc in
    match item.psig_desc with
    | Psig_value sdesc ->
        let (tdesc, _, newenv) =
          Typedecl.transl_value_decl env loc sdesc
            ~modal:(Sig_value
              (md_mode, sig_modalities.moda_modalities))
            ~why:Signature_item
        in
        Signature_names.check_value names tdesc.val_loc tdesc.val_id;
        mksig (Tsig_value tdesc) env loc,
        [Sig_value(tdesc.val_id, tdesc.val_val, Exported)],
        newenv
    | Psig_type (rec_flag, sdecls) ->
        let (decls, newenv, _shapes) =
          Typedecl.transl_type_decl env rec_flag sdecls
        in
        List.iter (fun td ->
          Signature_names.check_type names td.typ_loc td.typ_id;
        ) decls;
        let sig_items =
          map_rec_type_with_row_types ~rec_flag
            (fun rs td -> Sig_type(td.typ_id, td.typ_type, rs, Exported))
            decls
        in
        mksig (Tsig_type (rec_flag, decls)) env loc, sig_items, newenv
    | Psig_typesubst sdecls ->
        let (decls, newenv, _shapes) =
          Typedecl.transl_type_decl env Nonrecursive sdecls
        in
        List.iter (fun td ->
          if td.typ_kind <> Ttype_abstract || td.typ_manifest = None ||
             td.typ_private = Private
          then
            Error.log_and_raise td.typ_loc env Invalid_type_subst_rhs;
          let params = td.typ_type.type_params in
          if params_are_constrained params
          then
            Error.log_and_raise loc env
              With_cannot_remove_constrained_type;
          let info =
            let subst =
              Subst.Unsafe.add_type_function (Pident td.typ_id)
                ~params
                ~body:(Option.get td.typ_type.type_manifest)
                Subst.identity
            in
            Some (`Substituted_away subst)
          in
          Signature_names.check_type ?info names td.typ_loc td.typ_id
        ) decls;
        mksig (Tsig_typesubst decls) env loc, [], newenv
    | Psig_typext styext ->
        let (tyext, newenv, _shapes) =
          Typedecl.transl_type_extension false env item.psig_loc styext
        in
        let constructors = tyext.tyext_constructors in
        List.iter (fun ext ->
          Signature_names.check_typext names ext.ext_loc ext.ext_id
        ) constructors;
        let tsg = map_ext (fun es ext ->
            Sig_typext(ext.ext_id, ext.ext_type, es, Exported)
          ) constructors
        in
        mksig (Tsig_typext tyext) env loc,
        tsg,
        newenv
    | Psig_exception sext ->
        let (ext, newenv, _shapes) = Typedecl.transl_type_exception env sext in
        let constructor = ext.tyexn_constructor in
        Signature_names.check_typext names constructor.ext_loc
          constructor.ext_id;
        let tsg =
          Sig_typext(constructor.ext_id, constructor.ext_type,
                     Text_exception, Exported)
        in
        mksig (Tsig_exception ext) env loc, [tsg], newenv
    | Psig_module pmd ->
        let scope = Ctype.create_scope () in
        let modalities =
          transl_modalities
            ~default_modalities:sig_modalities.moda_modalities
            pmd.pmd_modalities
        in
        let tmty =
          Builtin_attributes.warning_scope pmd.pmd_attributes
            (fun () ->
              transl_modtype
                ~md_mode:(Mode.Modality.Const.apply_const
                  modalities.moda_modalities md_mode)
                env pmd.pmd_type)
        in
        let mty_type, md_modalities =
          apply_pmd_modalities env modalities tmty.mty_type
        in
        let tmty = {tmty with mty_type} in
        let pres =
          match tmty.mty_type with
          | Mty_alias p ->
              if Env.is_functor_arg p env then
                Error.log_and_raise pmd.pmd_loc env (Cannot_alias p);
              Mp_absent
          | _ -> Mp_present
        in
        let md = {
          md_type=tmty.mty_type;
          md_modalities = Modality.of_const md_modalities.moda_modalities;
          md_attributes=pmd.pmd_attributes;
          md_loc=pmd.pmd_loc;
          md_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
        }
        in
        log_functor_decl pmd.pmd_type md.md_uid;
        log_pure_functor_decl pmd md.md_uid;
        log_pure_functor_own_applications env md.md_uid md.md_type;
        let id, newenv =
          match pmd.pmd_name.txt with
          | None -> None, env
          | Some name ->
            let id, newenv =
              Env.enter_module_declaration ~scope name pres md
                ~mode:(With_regionality.of_const md_mode) env
            in
            Signature_names.check_module names pmd.pmd_name.loc id;
            Some id, newenv
        in
        let sig_item =
          mksig (Tsig_module {md_id=id; md_name=pmd.pmd_name;
                              md_uid=md.md_uid; md_presence=pres;
                              md_type=tmty;
                              md_modalities;
                              md_loc=pmd.pmd_loc;
                              md_attributes=pmd.pmd_attributes})
            env loc
        in
        let tsg =
          match id with
          | None -> []
          | Some id ->
              [Sig_module(id, pres, md, Trec_not, Exported, Mentionable)]
        in
        sig_item, tsg, newenv
    | Psig_modsubst pms ->
        let scope = Ctype.create_scope () in
        let path, md, _ =
          Env.lookup_module ~loc:pms.pms_manifest.loc pms.pms_manifest.txt env
        in
        let check_modsubst id sg =
          check_module_substitution ~loc env [Pident id] path sg
            ~error:(fun path inner ->
              Modsubst_makes_impure_functor_argument
                (pms.pms_name.txt, path, inner))
        in
        let aliasable = not (Env.is_functor_arg path env) in
        let md =
          if not aliasable then
            md
          else
            { md_type = Mty_alias path;
              md_modalities = Mode.Modality.(Const.id |> of_const);
              md_attributes = pms.pms_attributes;
              md_loc = pms.pms_loc;
              md_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
            }
        in
        let pres =
          match md.md_type with
          | Mty_alias _ -> Mp_absent
          | _ -> Mp_present
        in
        let id, newenv =
          Env.enter_module_declaration ~scope pms.pms_name.txt pres md
            ~mode:(With_regionality.of_const md_mode) env
        in
        let info =
          `Substituted_away (Subst.add_module id path Subst.identity)
        in
        Signature_names.check_module ~info names pms.pms_name.loc id;
        modsubst_checks := check_modsubst id :: !modsubst_checks;
        let sig_item =
          mksig (Tsig_modsubst {ms_id=id; ms_name=pms.pms_name;
                                ms_uid=md.md_uid; ms_manifest=path;
                                ms_txt=pms.pms_manifest; ms_loc=pms.pms_loc;
                                ms_attributes=pms.pms_attributes})
            env loc
        in
        sig_item, [], newenv
    | Psig_recmodule sdecls ->
        (* None of the modules have modes specified, since we're in a signature
           *)
        let sdecls = List.map (fun sdecl -> (sdecl, None)) sdecls in
        let (tdecls, newenv) =
          transl_recmodule_modtypes
            env
            ~sig_modalities:sig_modalities.moda_modalities
            ~md_mode
            sdecls in
        let decls =
          List.filter_map (fun (md, _, uid, _) ->
            match md.md_id with
            | None -> None
            | Some id -> Some (id, md, uid)
          ) tdecls
        in
        List.iter (fun (id, md, _uid) ->
          Signature_names.check_module names md.md_loc id;
        ) decls;
        let sig_items =
          map_rec (fun rs (id, md, uid) ->
            let d = {Types.md_type = md.md_type.mty_type;
                     md_modalities =
                       Mode.Modality.of_const md.md_modalities.moda_modalities;
                     md_attributes = md.md_attributes;
                     md_loc = md.md_loc;
                     md_uid = uid;
                    } in
            Sig_module(id, Mp_present, d, rs, Exported, Mentionable))
            decls []
        in
        mksig (Tsig_recmodule (List.map (fun (md, _, _, _) -> md) tdecls))
          env loc,
        sig_items,
        newenv
    | Psig_modtype pmtd ->
        let newenv, mtd, decl = transl_modtype_decl env pmtd in
        Signature_names.check_modtype names pmtd.pmtd_loc mtd.mtd_id;
        mksig (Tsig_modtype mtd) env loc,
        [Sig_modtype (mtd.mtd_id, decl, Exported)],
        newenv
    | Psig_modtypesubst pmtd ->
        let newenv, mtd, _decl = transl_modtype_decl env pmtd in
        let info =
          let mty = match mtd.mtd_type with
            | Some tmty -> tmty.mty_type
            | None ->
                (* parsetree invariant, see Ast_invariants *)
                assert false
          in
          let subst = Subst.Unsafe.add_modtype mtd.mtd_id mty Subst.identity in
          `Substituted_away subst
        in
        Signature_names.check_modtype ~info names pmtd.pmtd_loc mtd.mtd_id;
        mksig (Tsig_modtypesubst mtd) env loc,
        [],
        newenv
    | Psig_open sod ->
        let (od, newenv) = type_open_descr env sod in
        mksig (Tsig_open od) env loc, [], newenv
    | Psig_include (sincl, modalities) ->
        transl_include ~loc env sig_acc sincl modalities
    | Psig_class cl ->
        let (classes, newenv) = Typeclass.class_descriptions env cl in
        List.iter (fun cls ->
          let open Typeclass in
          let loc = cls.cls_id_loc.Location.loc in
          Signature_names.check_type names loc cls.cls_obj_id;
          Signature_names.check_class names loc cls.cls_id;
          Signature_names.check_class_type names loc cls.cls_ty_id;
        ) classes;
        let tsg =
          map_rec (fun rs cls ->
            let open Typeclass in
            [Sig_class(cls.cls_id, cls.cls_decl, rs, Exported);
             Sig_class_type(cls.cls_ty_id, cls.cls_ty_decl, rs, Exported);
             Sig_type(cls.cls_obj_id, cls.cls_obj_abbr, rs, Exported)]
          ) classes [] |> List.flatten
        in
        let typedtree =
          mksig (Tsig_class
                   (List.map (fun decr ->
                      decr.Typeclass.cls_info) classes)) env loc
        in
        typedtree, tsg, newenv
    | Psig_class_type cl ->
        let (classes, newenv) = Typeclass.class_type_declarations env cl in
        List.iter (fun decl ->
          let open Typeclass in
          let loc = decl.clsty_id_loc.Location.loc in
          Signature_names.check_class_type names loc decl.clsty_ty_id;
          Signature_names.check_type names loc decl.clsty_obj_id;
        ) classes;
        let tsg =
          map_rec (fun rs decl ->
            let open Typeclass in
            [Sig_class_type(decl.clsty_ty_id, decl.clsty_ty_decl, rs,
                            Exported);
             Sig_type(decl.clsty_obj_id, decl.clsty_obj_abbr, rs, Exported);
            ]
          ) classes []
          |> List.flatten
        in
        let typedtree =
          mksig
            (Tsig_class_type
               (List.map (fun decl -> decl.Typeclass.clsty_info) classes))
            env loc
        in
        typedtree, tsg, newenv
    | Psig_attribute attr ->
        Builtin_attributes.parse_standard_interface_attributes attr;
        let newenv =
          add_implicit_jkinds env
            (Builtin_attributes.get_implicit_jkind_attr attr)
        in
        mksig (Tsig_attribute attr) env loc, [], newenv
    | Psig_extension (ext, _attrs) ->
        raise (Error_forward (Builtin_attributes.error_of_extension ext))
    | Psig_jkind sdecl ->
        let id, newenv, decl = Typedecl.transl_jkind_decl env sdecl in
        Signature_names.check_jkind names decl.jkind_loc decl.jkind_id;
        let item = Sig_jkind(id, decl.jkind_jkind, Exported) in
        mksig (Tsig_jkind decl) env loc, [item], newenv
    | Psig_law _ ->
        Error.log_and_raise loc env Laws_not_supported
  in
  let rec transl_sig env sig_items sig_type = function
    | [] -> List.rev sig_items, List.rev sig_type, env
    | item :: srem -> begin
        match transl_sig_item env sig_type item with
        | exception exn when
            !Clflags.typing_recovery && Typing_recovery.is_recoverable exn ->
            transl_sig env sig_items sig_type srem
        | new_item, new_types, env ->
            transl_sig env
              (new_item :: sig_items)
              (List.rev_append new_types sig_type)
              srem
      end
  in
  Typing_recovery_state.with_saved_types
    ~save_part:(fun sg -> Cmt_format.Partial_signature sg)
    (fun () ->
       Builtin_attributes.warning_scope []
         (fun () ->
            let (trem, rem, final_env) =
              transl_sig (Env.in_signature true env) [] [] psg_items
            in
            List.iter (fun check -> check rem) (List.rev !modsubst_checks);
            let rem = Signature_names.simplify final_env names rem in
            { sig_items = trem; sig_type = rem; sig_final_env = final_env;
              sig_modalities; sig_sloc = psg_loc }))

and transl_modtype_decl env pmtd =
  Builtin_attributes.warning_scope pmtd.pmtd_attributes
    (fun () -> transl_modtype_decl_aux env pmtd)

and transl_modtype_decl_aux env
    {pmtd_name; pmtd_type; pmtd_attributes; pmtd_loc} =
  let tmty =
    Option.map (transl_modtype (Env.in_signature true env)) pmtd_type
  in
  let decl =
    {
     Types.mtd_type=Option.map (fun t -> t.mty_type) tmty;
     mtd_attributes=pmtd_attributes;
     mtd_loc=pmtd_loc;
     mtd_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
    }
  in
  let scope = Ctype.create_scope () in
  let (id, newenv) = Env.enter_modtype ~scope pmtd_name.txt decl env in
  let mtd =
    {
     mtd_id=id;
     mtd_name=pmtd_name;
     mtd_uid=decl.mtd_uid;
     mtd_type=tmty;
     mtd_attributes=pmtd_attributes;
     mtd_loc=pmtd_loc;
    }
  in
  newenv, mtd, decl

and transl_recmodule_modtypes env ~sig_modalities ~md_mode sdecls =
  let make_env curr =
    List.fold_left (fun env (id_shape, _, md, mode, _, _) ->
      let mode = Option.map (fun m -> m.mode_modes) mode in
      Option.fold ~none:env ~some:(fun (id, shape) ->
        Env.add_module_declaration ~check:true ~ment:Mentionable
          ~shape ~arg:true id Mp_present md ?mode env
      ) id_shape
    ) env curr
  in
  let transition env_c curr =
    List.map2
      (fun (pmd, _) (id_shape, id_loc, md, mmode, _, _) ->
        let modalities =
          transl_modalities ~default_modalities:sig_modalities
            pmd.pmd_modalities
        in
        let tmty =
          Builtin_attributes.warning_scope pmd.pmd_attributes
            (fun () ->
              transl_modtype
                ~md_mode:(Mode.Modality.Const.apply_const
                  modalities.moda_modalities md_mode)
                env_c pmd.pmd_type)
        in
        let mty_type, md_modalities =
          apply_pmd_modalities env modalities tmty.mty_type
        in
        let tmty = {tmty with mty_type} in
        let md =
          { md with
            Types.md_type = tmty.mty_type;
            md_modalities = Modality.of_const md_modalities.moda_modalities
          }
        in
        (id_shape, id_loc, md, mmode, md_modalities, tmty))
      sdecls curr in
  let map_mtys curr =
    List.filter_map
      (fun (id_shape, _, md, _, _, _) ->
         Option.map (fun (id, _) -> (id, md)) id_shape)
      curr
  in
  let scope = Ctype.create_scope () in
  let ids =
    List.map (fun (x, _) -> Option.map (Ident.create_scoped ~scope)
      x.pmd_name.txt)
      sdecls
  in
  let approx_env container =
    List.fold_left
      (fun env ->
         Option.fold ~none:env ~some:(fun id -> (* cf #5965 *)
           Env.enter_unbound_module (Ident.name id)
             (Mod_unbound_illegal_recursion
                { container; unbound = Ident.name id })
             env
         ))
      env ids
  in
  let init =
    List.map2
      (fun id (pmd, smmode) ->
         let md_uid = Uid.mk ~current_unit:(Env.get_current_unit ()) in
         let modalities =
           transl_modalities ~default_modalities:sig_modalities
             pmd.pmd_modalities
         in
         let md_type, md_modalities =
          approx_modtype (approx_env pmd.pmd_name.txt) pmd.pmd_type
          |> apply_pmd_modalities env modalities
         in
         let md_modalities = Modality.of_const md_modalities.moda_modalities in
         let md =
           { md_type;
             md_modalities;
             md_loc = pmd.pmd_loc;
             md_attributes = pmd.pmd_attributes;
             md_uid }
         in
         let id_shape =
           Option.map (fun id -> id, Shape.var md_uid id) id
         in
         let mmode =
           Option.map (fun smmode ->
            let tmmode = Typemode.transl_mode_annots smmode in
            let mmode =
              tmmode.mode_modes
              |> Mode.Const.apply_implications
              (* CR zqian: mode annotations on rec modules default to legacy for
              now. We can remove this workaround once [module type of] doesn't
              require zapping. *)
              |> With_locality.Const.Option.value
                   ~default:With_locality.Const.legacy
              |> With_locality.of_const
              |> with_locality_as_regionality
            in
            Staticity.submode_err (pmd.pmd_name.loc, Module)
              (Staticity.of_const ~hint:(Always_dynamic Recursive_module)
                 Dynamic)
              (With_regionality.proj_monadic Staticity mmode);
            { tmmode with mode_modes = mmode }) smmode
          in
         (id_shape, pmd.pmd_name, md, mmode, (), ()))
      ids sdecls
  in
  let env0 = make_env init in
  let dcl1 =
    Warnings.without_warnings
      (fun () -> transition env0 init)
  in
  let env1 = make_env dcl1 in
  check_recmod_decls env1 (map_mtys dcl1);
  let dcl2 = transition env1 dcl1 in
(*
  List.iter
    (fun (id, mty) ->
      Format.printf "%a: %a@." Printtyp.ident id Printtyp.modtype mty)
    dcl2;
*)
  let env2 = make_env dcl2 in
  check_recmod_decls env2 (map_mtys dcl2);
  let dcl2 =
    List.map2 (fun (pmd, _) (id_shape, id_loc, md, mmode, md_modalities, mty) ->
      let tmd =
        {md_id=Option.map fst id_shape; md_name=id_loc; md_type=mty;
         md_modalities;
         md_uid=md.Types.md_uid; md_presence=Mp_present;
         md_loc=pmd.pmd_loc;
         md_attributes=pmd.pmd_attributes}
      in
      tmd, mmode, md.Types.md_uid, Option.map snd id_shape
    ) sdecls dcl2
  in
  (dcl2, env2)

(* Try to convert a module expression to a module path. *)

exception Not_a_path

(* The functor applications in a module expression, with their locations,
   outermost first. *)
let rec module_applications acc mexp =
  match mexp.mod_desc with
  | Tmod_apply (f, a, _, _, _) ->
      module_applications (module_applications ((f, mexp.mod_loc) :: acc) f) a
  | Tmod_constraint (m, _, _, _) -> module_applications acc m
  | Tmod_ident _ | Tmod_structure _ | Tmod_functor _ | Tmod_apply_unit _
  | Tmod_unpack _ -> acc

let module_applications acc mexp = List.rev (module_applications acc mexp)

let module_functor_purity f =
  match Mtype.scrape_alias f.mod_env f.mod_type with
  | Mty_functor (_, _, _, kind) -> Some (Functor_kind.purity kind)
  | Mty_ident _ | Mty_signature _ | Mty_alias _ | Mty_strengthen _ -> None

let rec path_of_module mexp =
  match mexp.mod_desc with
  | Tmod_ident (p,_) -> p
  | Tmod_apply (funct, arg, _coercion, _, _)
    when !Clflags.applicative_functors ->
      Papply(path_of_module funct, path_of_module_arg arg)
  | Tmod_constraint (mexp, _, _, _) ->
      path_of_module mexp
  | (Tmod_structure _ | Tmod_functor _ | Tmod_apply_unit _ | Tmod_unpack _ |
    Tmod_apply _) ->
    raise Not_a_path

(* With [-pure-app-funct-args], a functor application is only applicative if
   its argument contains no functor applications. With [-pure-functor-args],
   if the functors applied in its argument are pure. *)
and path_of_module_arg mexp =
  let path = path_of_module mexp in
  match Path.flatten path with
  | `Contains_apply when !Clflags.pure_applicative_functor_args ->
      raise Not_a_path
  | `Contains_apply
    when Env.enforcing_pure_functor_args ()
         && List.exists
              (fun (f, _) ->
                 match module_functor_purity f with
                 | Some (Pure_inferred | Pure_marked) -> false
                 | Some Impure | None -> true)
              (module_applications [] mexp) ->
      raise Not_a_path
  | `Contains_apply | `Ok _ -> path

let path_of_module mexp =
 try Some (path_of_module mexp) with Not_a_path -> None


let path_of_module_arg mexp =
 try Some (path_of_module_arg mexp) with Not_a_path -> None

(* Check that all core type schemes in a structure
   do not contain non-generalized type variable *)

(** See [nongen_signature_item]. *)
let rec nongen_modtype env f g = function
    Mty_ident _ -> None
  | Mty_alias _ -> None
  | Mty_signature sg ->
      let env = Env.add_signature sg env in
      List.find_map (nongen_signature_item env f g) sg
  | Mty_functor(arg_opt, body, _, _) as mty ->
      g env mty;
      let env =
        match arg_opt with
        | Unit
        | Named (None, _, _) -> env
        | Named (Some id, param, mm_param) ->
            let mode =
              Mode.(
                mm_param
                |> with_locality_as_regionality
                |> With_regionality.disallow_right)
            in
            Env.add_module ~arg:true id Mp_present param ~mode env
      in
      nongen_modtype env f g body
  | Mty_strengthen (mty,_ ,_) -> nongen_modtype env f g mty

(** Recursively iterate a signature, and:
- call [f] on all value description types, which potentailly contain
  non-generalized type variables.
- call [g] on all module declaration types, which potentially contains loose
  mode variables. [g] is called on all module types, included nested ones.
  *)
and nongen_signature_item env f g = function
  | Sig_value(_id, desc, _) ->
      f env desc.val_type
      |> Option.map (fun vars -> (vars, desc))
  | Sig_module(_id, _, md, _, _, _) ->
      nongen_modtype env f g md.md_type
  | _ -> None

let remove_functor_mode_variables ~zap_scope = function
  | Mty_functor (arg_opt, _, mres, _) ->
      let zap_mode ~arg mode =
        if Language_extension.(is_at_least Mode_polymorphism Alpha) then begin
          With_locality.add_mode_to_zap_scope ~arg mode zap_scope
         end else begin
          With_locality.zap_to_legacy_force ~arg mode |> ignore
         end
      in
      zap_mode ~arg:false mres;
      begin match arg_opt with
      | Unit -> ()
      | Named (_, _, marg) -> zap_mode ~arg:true marg
      end
  | _ -> ()

let check_nongen_modtype ~zap_scope env loc mty =
  let rm_mty _env mty = remove_functor_mode_variables ~zap_scope mty in
  nongen_modtype env (Ctype.nongen_vars_in_schema ~zap_scope) rm_mty
    mty
  |> Option.iter (fun (vars, item) ->
      let vars = Btype.TypeSet.elements vars in
      let error =
        Non_generalizable_module { vars; item; mty }
      in
      Error.log_and_raise loc env error
    )

let check_nongen_signature_item ~zap_scope env sig_item =
  match sig_item with
    Sig_value(_id, vd, _) ->
      Ctype.nongen_vars_in_schema ~zap_scope env vd.val_type
      |> Option.iter (fun vars ->
          let vars = Btype.TypeSet.elements vars in
          let error =
            Non_generalizable { vars; expression = vd.val_type }
          in
          Error.log_and_raise vd.val_loc env error
        )
  | Sig_module (_id, _, md, _, _, _) ->
      check_nongen_modtype ~zap_scope env md.md_loc md.md_type
  | _ -> ()

let check_nongen_signature env sg =
  Mode.With_locality.with_zap_scope (fun ~zap_scope ->
      List.iter (check_nongen_signature_item ~zap_scope env) sg)

let remove_mode_and_jkind_variables env sg =
  Mode.With_locality.with_zap_scope(fun ~zap_scope ->
    let rm_ty _env ty =
      Ctype.remove_mode_and_jkind_variables
        ty ~zap_scope;
      None
    in
    let rm_mty _env mty = remove_functor_mode_variables ~zap_scope mty in
    List.find_map (nongen_signature_item env rm_ty rm_mty) sg |> ignore)

let remove_inference_variables_for_printing env sg =
  remove_mode_and_jkind_variables env sg;
  (* Printing [.mli] from [.ml], we zap to identity modality for legacy
     compatibility. *)
  let zap_modality = Ctype.zap_modalities_to_floor_if_modes_enabled_at Alpha in
  remove_modality_and_zero_alloc_variables_sg env ~zap_modality sg

(* Helpers for typing recursive modules *)

let anchor_submodule name anchor =
  match anchor, name with
  | None, _
  | _, None ->
      None
  | Some p, Some name ->
      Some(Pdot(p, name))

let anchor_recmodule = Option.map (fun id -> Pident id)

let enrich_type_decls anchor decls oldenv newenv =
  match anchor with
    None -> newenv
  | Some p ->
      List.fold_left
        (fun e info ->
          let id = info.typ_id in
          let info' =
            Mtype.enrich_typedecl oldenv (Pdot(p, Ident.name id))
              id info.typ_type
          in
            Env.add_type ~check:true id info' e)
        oldenv decls

let enrich_module_type anchor name mty env =
  match anchor, name with
  | None, _
  | _, None ->
      mty
  | Some p, Some name ->
      Mtype.enrich_modtype env (Pdot(p, name)) mty

let check_recmodule_inclusion env bindings =
  (* PR#4450, PR#4470: consider
        module rec X : DECL = MOD  where MOD has inferred type ACTUAL
     The "natural" typing condition
        E, X: ACTUAL |- ACTUAL <: DECL
     leads to circularities through manifest types.
     Instead, we "unroll away" the potential circularities a finite number
     of times.  The (weaker) condition we implement is:
        E, X: DECL,
           X1: ACTUAL,
           X2: ACTUAL{X <- X1}/X1
           ...
           Xn: ACTUAL{X <- X(n-1)}/X(n-1)
        |- ACTUAL{X <- Xn}/Xn <: DECL{X <- Xn}
     so that manifest types rooted at X(n+1) are expanded in terms of X(n),
     avoiding circularities.  The strengthenings ensure that
     Xn.t = X(n-1).t = ... = X2.t = X1.t.
     N can be chosen arbitrarily; larger values of N result in more
     recursive definitions being accepted.  A good choice appears to be
     the number of mutually recursive declarations. *)

  let subst_and_strengthen scope s id mty =
    let mty = Subst.modtype (Rescope scope) s mty in
    match id with
    | None -> mty
    | Some id ->
        Mtype.strengthen ~aliasable:false mty (Subst.module_path s (Pident id))
  in

  let rec check_incl first_time n env s =
    let scope = Ctype.create_scope () in
    if n > 0 then begin
      (* Generate fresh names Y_i for the rec. bound module idents X_i *)
      let bindings1 =
        List.map
          (fun (id, _name, _mty_decl, _modl,
                mty_actual, _mmode, _attrs, _loc, shape, _uid) ->
             let ids =
               Option.map
                 (fun id -> (id, Ident.create_scoped ~scope (Ident.name id))) id
             in
             (ids, mty_actual, shape))
          bindings in
      (* Enter the Y_i in the environment with their actual types substituted
         by the input substitution s *)
      let env' =
        List.fold_left
          (fun env (ids, mty_actual, shape) ->
             match ids with
             | None -> env
             | Some (id, id') ->
               let mty_actual' =
                 if first_time
                 then mty_actual
                 else subst_and_strengthen scope s (Some id) mty_actual
               in
               Env.add_module ~arg:false ~shape id' Mp_present mty_actual' env)
          env bindings1 in
      (* Build the output substitution Y_i <- X_i *)
      let s' =
        List.fold_left
          (fun s (ids, _mty_actual, _shape) ->
             match ids with
             | None -> s
             | Some (id, id') -> Subst.add_module id (Pident id') s)
          Subst.identity bindings1 in
      (* Recurse with env' and s' *)
      check_incl false (n-1) env' s'
    end else begin
      (* Base case: check inclusion of s(mty_actual) in s(mty_decl)
         and insert coercion if needed *)
      let check_inclusion
            (id, name, mty_decl, modl, mty_actual, mode_decl, attrs, loc, shape
            ,uid) =
        let mty_decl' = Subst.modtype (Rescope scope) s mty_decl.mty_type
        and mty_actual' = subst_and_strengthen scope s id mty_actual in
        let modes : Includemod.modes =
          Specific (modl.mod_mode, mode_decl.mode_modes)
        in
        let coercion, shape =
          try
            Includemod.modtypes_constraint ~self_check:false ~shape
              ~loc:modl.mod_loc ~mark:true
              env ~modes mty_actual' mty_decl'
          with Includemod.Error msg ->
            Error.log_or_raise modl.mod_loc env (Not_included msg);
            (Tcoerce_none, shape)
        in
        let modl' =
            { mod_desc = Tmod_constraint(modl, mty_decl.mty_type,
                Tmodtype_explicit (mty_decl, mode_decl), coercion);
              mod_type = mty_decl.mty_type;
              mod_mode =
                With_regionality.disallow_right mode_decl.mode_modes, None;
              mod_env = env;
              mod_loc = modl.mod_loc;
              mod_attributes = [];
             } in
        let mb =
          {
            mb_id = id;
            mb_name = name;
            mb_uid = uid;
            mb_presence = Mp_present;
            mb_expr = modl';
            mb_attributes = attrs;
            mb_loc = loc;
          }
        in
        mb, shape, uid
      in
      List.map check_inclusion bindings
    end
  in
  (* [n_max = List.length bindings] is taken from the upstream compiler.
     It's still insufficient to check some cases, but we stop there. *)
  let n_max = List.length bindings in
  let check depth = check_incl true depth env Subst.identity in
  let attempt depth =
    if depth >= n_max
    then None
    else
      match check depth with
      | result -> Some result
      | exception (Out_of_memory | Stack_overflow | Sys.Break as exn) ->
        raise exn
      (* Fall back to a more exhaustive check on compiler errors. *)
      | exception _ -> None
  in
  (* Attempt depths 1 and 2 first to save on compilation time
     in the successful case. *)
  match attempt 1 with
  | Some result -> result
  | None ->
  match attempt 2 with
  | Some result -> result
  | None -> check n_max

(* Helper for unpack *)

let rec package_constraints_sig env loc sg constrs =
  List.map
    (function
      | Sig_type (id, ({type_params=[]} as td), rs, priv)
        when List.mem_assoc [Ident.name id] constrs ->
          let ty = List.assoc [Ident.name id] constrs in
          let reason =
            Format_doc.asprintf
              "package constraint path=%a"
              Path.print
              (Pident id)
          in
          Sig_type
            ( id,
              { td with
                type_manifest = Some ty;
                type_ikind = Types.ikinds_todo reason
              },
              rs,
              priv )
      | Sig_module (id, pres, md, rs, priv, ment) ->
          let rec aux = function
            | (m :: ((_ :: _) as l), t) :: rest when m = Ident.name id ->
                (l, t) :: aux rest
            | _ :: rest -> aux rest
            | [] -> []
          in
          let md =
            {md with
             md_type = package_constraints env loc md.md_type (aux constrs)
            }
          in
          Sig_module (id, pres, md, rs, priv, ment)
      | item -> item
    )
    sg

and package_constraints env loc mty constrs =
  if constrs = [] then mty
  else begin
    match Mtype.scrape env mty with
    | Mty_signature sg ->
        Mty_signature (package_constraints_sig env loc sg constrs)
    | mty ->
      let rec ident = function
          Mty_ident p -> p
        | Mty_strengthen (mty,_,_) -> ident mty
        | Mty_functor _ | Mty_alias _ | Mty_signature _ -> assert false
      in
      Error.log_and_raise loc env
        (Cannot_scrape_package_type (ident mty))
  end

let modtype_of_package env loc pack =
  (* We call Ctype.duplicate_type to ensure that the types being added to the
     module type are at generic_level. *)
  let mty =
    package_constraints env loc (Mty_ident pack.pack_path)
      (List.map (fun (n, t) -> n, Ctype.duplicate_type t) pack.pack_cstrs)
  in
  Subst.modtype Keep Subst.identity mty

(* CR zqian: [package_subtype] should take [modes], but piping this through
  [ctype] is too much. Instead, we take the conservative approach. *)
let package_subtype env pack1 pack2 =
  let mkmty pack =
    let fl =
      List.filter (fun (_n,t) -> Ctype.closed_type_expr t) pack.pack_cstrs in
    modtype_of_package env Location.none {pack with pack_cstrs = fl}
  in
  match mkmty pack1, mkmty pack2 with
  | exception Error.In_context (_, _, Cannot_scrape_package_type r) ->
      Result.Error (Errortrace.Package_cannot_scrape r)
  | mty1, mty2 ->
    let loc = Location.none in
    match Includemod.modtypes ~loc ~mark:true env ~modes:All mty1 mty2 with
    | Tcoerce_none -> Ok ()
    | c ->
        let msg =
          Includemod_errorprinter.coercion_in_package_subtype env mty1 c
        in
        Result.Error (Errortrace.Package_coercion msg)
    | exception Includemod.Error e ->
        let msg = doc_printf "%a" Includemod_errorprinter.err_msgs e in
        Result.Error (Errortrace.Package_inclusion msg)

let () = Ctype.package_subtype := package_subtype

let wrap_constraint_package env mark arg mty mode explicit =
  let mty1 = Subst.modtype Keep Subst.identity arg.mod_type in
  let mty2 = Subst.modtype Keep Subst.identity mty in
  let modes : Includemod.modes = Specific (arg.mod_mode, mode) in
  let coercion =
    try
      Includemod.modtypes ~loc:arg.mod_loc env ~mark ~modes mty1 mty2
    with Includemod.Error msg ->
      Error.log_or_raise arg.mod_loc env (Not_included msg);
      Tcoerce_none
  in
  { mod_desc = Tmod_constraint(arg, mty, explicit, coercion);
    mod_type = mty;
    mod_mode = With_regionality.disallow_right mode, None;
    mod_env = env;
    mod_attributes = [];
    mod_loc = arg.mod_loc }

let wrap_constraint_with_shape ~self_check env mark arg mty mode
  shape explicit =
  let modes : Includemod.modes = Specific (arg.mod_mode, mode) in
  let coercion, shape =
    try
      Includemod.modtypes_constraint ~self_check ~shape ~loc:arg.mod_loc env
        ~mark ~modes arg.mod_type mty
    with Includemod.Error msg ->
      Error.log_or_raise arg.mod_loc env (Not_included msg);
      Tcoerce_none, Shape.dummy_mod
  in
  { mod_desc = Tmod_constraint(arg, mty, explicit, coercion);
    mod_type = mty;
    mod_mode = With_regionality.disallow_right mode, None;
    mod_env = env;
    mod_attributes = [];
    mod_loc = arg.mod_loc }, shape

(* Type a module value expression *)


(* These describe the X in [F(X)] (which might be missing, for [F ()]) *)
type argument_summary = {
  is_syntactic_unit: bool;
  arg: Typedtree.module_expr;
  path: Path.t option;
  shape: Shape.t
}

type application_summary = {
  loc: Location.t;
  attributes: attributes;
  f_loc: Location.t; (* loc for F *)
  arg: argument_summary option (* None for () *)
}

let simplify_app_summary app_view = match app_view.arg with
  | None ->
    Includemod.Error.Unit, Mty_signature [], Typedtree.min_mode_with_locks
  | Some arg ->
    let mty = arg.arg.mod_type in
    let mode = arg.arg.mod_mode in
    match arg.is_syntactic_unit , arg.path with
    | true , _      -> Includemod.Error.Empty_struct, mty, mode
    | false, Some p -> Includemod.Error.Named p, mty, mode
    | false, None   -> Includemod.Error.Anonymous, mty, mode

(* With -pure-functor-log, log the functor applications in the arguments of
   an application of [funct] to [args]. *)
let log_module_arg_applications funct args =
  if Env.logging_pure_functors () then
    ignore
      (List.fold_left (fun outer (arg : application_summary) ->
           match arg.arg with
           | None -> None
           | Some { arg; path; _ } ->
               begin match path_of_module arg with
               | Some arg_path ->
                   List.iter (fun (f, loc) ->
                       match path_of_module f with
                       | Some inner ->
                           Env.log_nested_application f.mod_env ~ctx:"module"
                             ~outer ~inner ~purity:(module_functor_purity f)
                             ~arg:arg_path loc
                       | None -> ())
                     (List.rev (module_applications [] arg))
               | None -> ()
               end;
               match outer, path with
               | Some outer, Some path -> Some (Papply (outer, path))
               | _ -> None)
          (path_of_module funct) args
       : Path.t option)

let check_package_closed ~loc ~env ~typ fl =
  if List.exists (fun (_n, t) -> not (Ctype.closed_type_expr t)) fl
  then
    Error.log_and_raise loc env (Incomplete_packed_module typ)

let not_principal msg = Warnings.Not_principal (Format_doc.Doc.msg msg)

let rec type_module ?alias ~strengthen ~funct_body anchor env smod =
  let md, shape =
    type_module_maybe_hold_locks ?alias ~hold_locks:false ~strengthen
      ~funct_body anchor env smod
  in
  md, shape

and type_module_maybe_hold_locks ?(alias=false) ~hold_locks ~strengthen
    ~funct_body anchor env smod =
  let delayed () =
    Builtin_attributes.warning_scope smod.pmod_attributes
      (fun () -> type_module_aux ~alias ~hold_locks ~strengthen ~funct_body
          anchor env smod)
  in
  if !Clflags.typing_recovery then
    Typing_recovery_state.with_saved_types (fun () ->
        try delayed ()
        with exn when Typing_recovery.is_recoverable exn  ->
          { mod_desc = Tmod_structure {
                str_items = [];
                str_type = [];
                str_final_env = env;
              };
            mod_type = Mty_signature [];
            mod_mode = With_regionality.(disallow_right min), None;
            mod_env = env;
            mod_attributes =
              Typing_recovery_state.recovery_attributes smod.pmod_attributes;
            mod_loc = smod.pmod_loc },
          Shape.dummy_mod)
  else delayed ()

and type_module_aux ~alias ~hold_locks ~strengthen ~funct_body anchor env
    smod =
  (* If the module is an identifier, there might be locks between the
  declaration site and the use site.
  - If [hold_locks] is [true], the locks are held and stored in [mod_mode].
  - If [hold_locks] is [false], the locks are walked.

  If the module is not an identifier, [hold_locks] has no effect. *)
  match smod.pmod_desc with
    Pmod_ident lid ->
      let path, mode_with_locks =
        Env.lookup_module_path ~load:(not alias) ~loc:smod.pmod_loc lid.txt env
      in
      type_module_path_aux ~alias ~hold_locks ~strengthen env path
        mode_with_locks lid smod
  | Pmod_structure sstr ->
      Env.check_no_open_quotations smod.pmod_loc env Env.Struct_qt;
      let (str, sg, mode, names, shape, _finalenv) =
        type_structure ~funct_body anchor env sstr in
      let md =
        { mod_desc = Tmod_structure str;
          mod_type = Mty_signature sg;
          mod_mode = With_regionality.disallow_right mode, None;
          mod_env = env;
          mod_attributes = smod.pmod_attributes;
          mod_loc = smod.pmod_loc }
      in
      let sg' = Signature_names.simplify _finalenv names sg in
      let md, shape =
        if List.length sg' = List.length sg then md, shape else
        wrap_constraint_with_shape ~self_check:true env false md
          (Mty_signature sg') mode shape Tmodtype_implicit
      in
      md, shape
  | Pmod_functor(arg_opt, sbody) ->
      let named, marked =
        match arg_opt with
        | Unit -> false, false
        | Named _ -> true, has_pure_attr smod.pmod_attributes
      in
      let sbody =
        if marked then mark_chain_pure mark_mexp_pure sbody else sbody
      in
      let mode_with_locality, closed_over_mode =
        register_allocation sbody.pmod_loc
      in
      let newenv =
        Env.add_closure_lock
          (smod.pmod_loc, Functor)
          closed_over_mode.comonadic env
      in
      let staticity, ~funct_hint, ~res_hint =
        transl_functor_staticity_of_parameter arg_opt
      in
      Staticity.submode_err (smod.pmod_loc, Functor)
        (Staticity.of_const ~hint:funct_hint staticity)
        (With_regionality.proj_monadic Staticity closed_over_mode);
      let t_arg, ty_arg, newenv, funct_shape_param, funct_body =
        match arg_opt with
        | Unit ->
          Unit, Types.Unit, newenv, Shape.for_unnamed_functor_param, false
        | Named (param, smty, smode) ->
          (* unspecified mode axes defaults to legacy *)
          let tmode = Typemode.transl_mode_with_locality smode in
          let mode = With_locality.of_const tmode.mode_modes in
          let mty = transl_modtype_functor_arg env smty in
          let scope = Ctype.create_scope () in
          let (id, newenv, var) =
            match param.txt with
            | None -> None, newenv, Shape.for_unnamed_functor_param
            | Some name ->
              let md_uid =  Uid.mk ~current_unit:(Env.get_current_unit ()) in
              let arg_md =
                { md_type = mty.mty_type;
                  md_modalities = Modality.undefined;
                  md_attributes = [];
                  md_loc = param.loc;
                  md_uid;
                }
              in
              let id = Ident.create_scoped ~scope name in
              let shape = Shape.var md_uid id in
              let mode = with_locality_as_regionality mode in
              let newenv =
                Env.add_module_declaration ~ment:Mentionable
                  ~shape ~arg:true ~check:true id Mp_present arg_md ~mode
                  newenv
              in
              Some id, newenv, id
          in
          Named (id, param, mty, tmode), Types.Named (id, mty.mty_type, mode),
          newenv, var, true
      in

      let (body, body_shape), pf_info =
        with_pure_functor_info ~marked ~named smod.pmod_loc (fun () ->
        with_app_enclosing ~funct_body smod.pmod_loc (fun () ->
          log_functor ~funct_body smod.pmod_loc (fun () ->
            type_module ~strengthen:true ~funct_body None newenv sbody)))
      in
      let purity = functor_purity_of_body newenv pf_info body.mod_type in
      let res_type =
        if named then
          clean_impure_functor_result ~body ~loc:smod.pmod_loc newenv
            (Functor_kind.make staticity purity) body.mod_type
        else body.mod_type
      in
      let body_mode = mode_without_locks_exn body.mod_mode in
      let ret_mode = With_locality.newvar 0 in
      With_regionality.submode_exn
        body_mode
        (ret_mode |> with_locality_as_regionality);
      Staticity.submode_err (body.mod_loc, Module)
        (Staticity.of_const ~hint:res_hint staticity)
        (With_locality.proj_monadic Staticity ret_mode);
      (* Apply currying constraints if the body is a functor,
         similar to constraints for functions. *)
      (match body.mod_type with
       | Mty_functor _ ->
         (match ty_arg with
          | Unit -> ()
          | Named (_, _, param_mode) ->
            With_locality.submode_exn
              (With_locality.close_over param_mode)
              ret_mode);
         With_locality.submode_exn
           (With_locality.partial_apply mode_with_locality)
           ret_mode
       | _ -> ());
      { mod_desc = Tmod_functor (t_arg, body, staticity);
        mod_type =
          Mty_functor(ty_arg, res_type, ret_mode,
                      Functor_kind.make staticity purity);
        mod_mode = With_regionality.disallow_right closed_over_mode, None;
        mod_env = env;
        mod_attributes = smod.pmod_attributes;
        mod_loc = smod.pmod_loc },
      Shape.abs funct_shape_param body_shape
  | Pmod_apply _ | Pmod_apply_unit _ ->
      type_application smod.pmod_loc ~strengthen ~funct_body env smod
  | Pmod_constraint(sarg, smty, smode) ->
      (* Only hold locks if coercion *)
      let hold_locks = Option.is_some smty in
      let tmode = Typemode.transl_mode_annots smode in
      let mode =
        { tmode with mode_modes = new_mode_var_from_annots tmode.mode_modes }
      in
      let arg, arg_shape =
        type_module_maybe_hold_locks ~alias ~hold_locks ~strengthen:true
          ~funct_body anchor env sarg
      in
      let md, final_shape =
        match smty with
        | None ->
            let arg_mode = Typedtree.mode_without_locks_exn arg.mod_mode in
            With_regionality.submode_err
              (sarg.pmod_loc, Module)
              arg_mode
              mode.mode_modes;
            { arg with
              mod_mode =
                (Mode.With_regionality.disallow_right mode.mode_modes, None)},
            arg_shape
        | Some smty ->
            let mty = transl_modtype env smty in
            wrap_constraint_with_shape ~self_check:false env true arg
              mty.mty_type mode.mode_modes arg_shape
              (Tmodtype_explicit (mty, mode))
      in
      { md with
        mod_loc = smod.pmod_loc;
        mod_attributes = smod.pmod_attributes;
      },
      final_shape
  | Pmod_unpack sexp ->
      let mode = With_regionality.newvar 0 in
      let type_exp env =
        Ctype.with_local_level_generalize_structure_if_principal
          ~before_generalize:Typecore.generalize_structure_exp
          (fun () -> Typecore.type_exp env sexp
            ~mode:(With_regionality.disallow_left mode))
      in
      let exp =
        match pf_context ~funct_body with
        | Some info when info.pf_marked || not (pure_functor_body ~funct_body)
          ->
            pf_type_with_stateless ~info ~env
              ~reason:"unpack" ~describe:(fun _ -> sexp.pexp_loc, "")
              ~normal:(fun () -> type_exp env)
              ~pure:Typecore.is_strictly_pure_value
              ~binds:(fun _ -> true)
              ~stateless:(fun () ->
                type_exp (stateless_env sexp.pexp_loc env))
        | info_opt ->
            let exp =
              if not (pure_functor_body ~funct_body) then type_exp env
              else
                type_pure_or_stateless
                  ~keep_normal:
                    (Option.is_some !Clflags.pure_applicative_functors_log)
                  ~normal:(fun () -> type_exp env)
                  ~check:(fun exp ->
                    if Typecore.is_pure_value exp then Ok () else Error ())
                  ~stateless:(fun () ->
                    type_exp (stateless_env sexp.pexp_loc env))
                  ~on_impure:(fun () ->
                    impure_functor_body sexp.pexp_loc Impure_unpack)
                  ~on_stateless:(fun () ->
                    impure_functor_body sexp.pexp_loc Stateless_ok) ()
            in
            (* With -pure-app-funct, record whether an unmarked functor is
               pure for inference. *)
            if Option.is_some info_opt
            && not (Typecore.is_strictly_pure_value exp)
            then pf_note_impure ~funct_body env sexp.pexp_loc "unpack";
            exp
      in
      let mode =
        With_regionality.join
          [With_regionality.disallow_right mode;
           With_regionality.min_with_monadic Staticity
              (Staticity.of_const ~hint:Mod_unpack Staticity.Dynamic) ]
      in
      let mty =
        match get_desc (Ctype.expand_head env exp.exp_type) with
          Tpackage pack ->
            check_package_closed ~loc:smod.pmod_loc ~env ~typ:exp.exp_type
              pack.pack_cstrs;
            if !Clflags.principal &&
              not (Typecore.generalizable (Btype.generic_level-1) exp.exp_type)
            then
              Location.prerr_warning smod.pmod_loc
                (not_principal "this module unpacking");
            modtype_of_package env smod.pmod_loc pack
        | Tvar _ ->
            Typecore.Error.log_and_raise
              smod.pmod_loc env Typecore.Cannot_infer_signature
        | _ ->
            Error.log_and_raise smod.pmod_loc env
              (Not_a_packed_module exp.exp_type)
      in
      check_for_generated_type_or_jkind ~funct_body env smod.pmod_loc mty
        (fun tj -> Not_allowed_in_functor_body tj);
      { mod_desc = Tmod_unpack(exp, mty);
        mod_type = mty;
        mod_mode = mode, None;
        mod_env = env;
        mod_attributes = smod.pmod_attributes;
        mod_loc = smod.pmod_loc },
      Shape.leaf_for_unpack
  | Pmod_extension ext ->
      raise (Error_forward (Builtin_attributes.error_of_extension ext))
  | Pmod_hole ->
      Typecore.Error.log_and_raise smod.pmod_loc env Typecore.Unexpected_hole
  | Pmod_instance glob ->
      Language_extension.assert_enabled ~loc:smod.pmod_loc Instances ();
      let glob = instance_name ~loc:smod.pmod_loc env glob in
      let path, mode_with_locks =
        Env.lookup_module_instance_path ~load:(not alias) ~loc:smod.pmod_loc
          glob env
      in
      let lid =
        (* Only used by [untypeast] *)
        let name =
          Format_doc.asprintf "*instance %a*" Global_module.Name.print glob
        in
        Location.(mkloc (Lident name) (ghostify smod.pmod_loc))
      in
      type_module_path_aux ~alias ~hold_locks ~strengthen env path
        mode_with_locks lid smod

and type_module_path_aux ~alias ~hold_locks ~strengthen env path
  (mode, locks) (lid : _ loc) smod =
  let mod_mode =
    if hold_locks then mode, Some (locks, lid.txt, lid.loc)
    else
      let vmode =
        Env.walk_locks ~env ~loc:lid.loc lid.txt ~item:Module None (mode, locks)
      in
      vmode, None
  in
  let md = { mod_desc = Tmod_ident (path, lid);
             mod_type = Mty_alias path;
             mod_mode;
             mod_env = env;
             mod_attributes = smod.pmod_attributes;
             mod_loc = smod.pmod_loc } in
  let aliasable = not (Env.is_functor_arg path env) in
  let shape =
    Env.shape_of_path ~namespace:Shape.Sig_component_kind.Module env path
  in
  let shape = if alias && aliasable then Shape.alias shape else shape in
  let md =
    if alias && aliasable then
      (Env.add_required_global path env; md)
    else begin
      let mty = Mtype.find_type_of_module
          ~strengthen ~aliasable env path
      in
      match mty with
      | Mty_alias p1 when not alias ->
          let p1 = Env.normalize_module_path (Some smod.pmod_loc) env p1 in
          let mty = Includemod.expand_module_alias
              ~strengthen env p1 in
          { md with
            mod_desc =
              Tmod_constraint (md, mty, Tmodtype_implicit,
                               Tcoerce_alias (env, path, Tcoerce_none));
            mod_type = mty }
      | mty ->
          { md with mod_type = mty }
    end
  in
  md, shape

and type_application loc ~strengthen ~funct_body env smod =
  let rec extract_application ~funct_body env sargs smod =
    match smod.pmod_desc with
    | Pmod_apply (f, sarg) ->
        let arg, shape =
          type_module_maybe_hold_locks ~hold_locks:true ~strengthen:true
            ~funct_body None env sarg
        in
        let summary = {
          loc = smod.pmod_loc;
          attributes = smod.pmod_attributes;
          f_loc = f.pmod_loc;
          arg = Some {
            is_syntactic_unit = sarg.pmod_desc = Pmod_structure [];
            arg;
            path = path_of_module_arg arg;
            shape;
          }
        } in
        extract_application ~funct_body env (summary::sargs) f
    | Pmod_apply_unit f ->
        let summary = {
          loc = smod.pmod_loc;
          attributes = smod.pmod_attributes;
          f_loc = f.pmod_loc;
          arg = None
        } in
        extract_application ~funct_body env (summary::sargs) f
    | _ -> smod, sargs
  in
  let sfunct, args = extract_application ~funct_body env [] smod in
  (* -pure-app-funct-generative: apply the functor without strengthening it,
     so that its abstract types are fresh at each application. *)
  let generative =
    match sfunct.pmod_desc with
    | Pmod_ident lid
      when Option.is_some !Clflags.pure_applicative_functors_generative ->
    begin
        (* [~use:false]: this extra lookup must not mark uses or report
           alerts, which [type_module] does within the right attribute
           scope. *)
        match
          Env.lookup_module_path ~use:false ~load:true ~loc lid.txt env
        with
        | path, _ -> begin
            match generative_functor_uid path env with
            | Some uid ->
                add_uid generative_uses uid;
                Some uid
            | None -> None
          end
        | exception _ -> None
      end
    | _ -> None
  in
  let funct, funct_shape =
    let has_path { arg } = match arg with
      | None | Some { path = None } -> false
      | Some { path = Some _ } -> true
    in
    let strengthen =
      strengthen && List.for_all has_path args && Option.is_none generative
    in
    type_module ~strengthen ~funct_body None env sfunct
  in
  begin match smod.pmod_desc with
  | Pmod_apply _
    when List.for_all (fun { arg; _ } -> Option.is_some arg) args ->
      log_application ~funct_body env smod funct ~nargs:(List.length args)
  | _ -> ()
  end;
  log_module_arg_applications funct args;
  if Env.logging_pure_functors () then begin
    match path_of_module funct, Mtype.scrape_alias env funct.mod_type with
    | Some f_path, (Mty_functor (_, _, _, kind) as mty) ->
        Env.log_functor_with_own_applications ~ctx:"module" env f_path
          (Some (Functor_kind.purity kind)) mty smod.pmod_loc
    | _ -> ()
  end;
  let md, shape =
    List.fold_left
      (type_one_application ~ctx:(loc, sfunct, funct, args) funct_body env)
      (funct, funct_shape) args
  in
  match generative with
  | None -> md, shape
  | Some uid ->
      { md with mod_type = tag_generative_types env uid md.mod_type }, shape

and type_one_application ~ctx:(apply_loc,sfunct,md_f,args)
    funct_body env (funct, funct_shape) app_view =
  (* Applying a functor runs its body, which can perform a free effect if the
     functor closes over a yielding value (its own mode) or is given a yielding
     argument (the argument's mode). *)
  let functor_application_yielding ~funct_mode ~arg_mode =
    let yielding m = With_regionality.proj_comonadic Yielding m in
    Ctype.create_yielding_mode_l
      (Yielding.join
         [yielding funct_mode; yielding arg_mode])
  in
  (* CR modes: Apply currying constraints if the application is partial
     and returns a functor, similar to constraints for functions.

     Since functors don't have syntactic arity, here we guess conservatively
     and always assume a returned functor is curried. If the body is, e.g.,
     just some identifier that happens to be a functor, this is unnecessary.

     Internal ticket 1534. *)
  let check_curried_application_complete ~loc ~mty_res ~mode_res ~mode_arg =
    match Mtype.scrape_alias env mty_res with
    | Mty_functor _ ->
        let mode_fun = mode_without_locks_exn funct.mod_mode in
        With_regionality.submode_err
          (loc, Module)
          (With_regionality.partial_apply mode_fun)
          mode_res;
        Option.iter
          (fun mode_arg ->
            With_regionality.submode_err (loc, Module)
              (With_regionality.close_over mode_arg) mode_res)
          mode_arg
    | _ -> ()
  in
  match Mtype.scrape_alias env funct.mod_type with
  | Mty_functor (Unit, mty_res, mm_res, kind) ->
      assert (Functor_kind.staticity kind = Staticity.Dynamic);
      if pure_functor_body ~funct_body then
        impure_functor_body app_view.loc Generative_functor_application;
      pf_note_impure ~funct_body env app_view.loc "generative-app";
      begin match app_view.arg with
        | None -> ()
        | Some arg ->
          if arg.is_syntactic_unit then
            (* this call to warning_scope allows e.g.
               [ F (struct end [@warning "-73"]) ]
               not to warn; useful when generating code that must
               work over multiple versions of OCaml *)
            Builtin_attributes.warning_scope arg.arg.mod_attributes @@ fun () ->
            Location.prerr_warning arg.arg.mod_loc
              Warnings.Generative_application_expects_unit
          else
            Error.log_and_raise app_view.f_loc env Apply_generative;
      end;
      check_for_generated_type_or_jkind ~funct_body env apply_loc funct.mod_type
        (fun tj -> Not_allowed_in_functor_body tj);
      check_curried_application_complete
        ~loc:app_view.loc
        ~mty_res
        ~mode_res:(with_locality_as_regionality mm_res)
        ~mode_arg:None;
      { mod_desc = Tmod_apply_unit(funct, Mode.Yielding.newvar 0);
        mod_type = mty_res;
        mod_mode =
          with_locality_as_regionality
            (With_locality.disallow_right mm_res),
          None;
        mod_env = env;
        mod_attributes = app_view.attributes;
        mod_loc = funct.mod_loc },
      Shape.app funct_shape ~arg:Shape.dummy_mod
  | Mty_functor (Named (param, mty_param, mm_param), mty_res, mm_res, kind)
      as mty_functor ->
      let staticity = Functor_kind.staticity kind in
      let mm_param = with_locality_as_regionality mm_param in
      let mm_res = with_locality_as_regionality mm_res in
      let apply_error () : Includemod.Apply_error.t =
        let args = List.map simplify_app_summary args in
        let mty_f = md_f.mod_type in
        let app_name = match sfunct.pmod_desc with
          | Pmod_ident l -> Includemod.Named_leftmost_functor l.txt
          | _ -> Includemod.Anonymous_functor
        in
        { loc=apply_loc;env;app_name;mty_f;args }
      in
      let funct_mode = mode_without_locks_exn funct.mod_mode in
      begin match app_view with
      | { arg = None; loc = app_loc; attributes = app_attributes; _ } ->
          Includemod.Apply_error.log_or_raise (apply_error ());
          { mod_desc =
              Tmod_apply_unit
                (funct,
                 functor_application_yielding ~funct_mode
                   ~arg_mode:
                     (With_regionality.disallow_right With_regionality.legacy));
            mod_type = mty_res;
            mod_env = env;
            mod_attributes = app_attributes;
            mod_loc = app_loc;
            mod_mode = With_regionality.(disallow_right min), None },
          funct_shape
      | { loc = app_loc; attributes = app_attributes;
          arg = Some { shape = arg_shape; path = arg_path; arg } } ->
      let coercion =
        try Includemod.modtypes ~loc:arg.mod_loc ~mark:true env
              arg.mod_type mty_param
              ~modes:(Specific (arg.mod_mode, mm_param))
        with Includemod.Error _ ->
          Includemod.Apply_error.log_or_raise (apply_error ());
          Tcoerce_none
      in
      let mty_appl =
        match arg_path with
        | Some path ->
            let scope = Ctype.create_scope () in
            let subst =
              match param with
              | None -> Subst.identity
              | Some p ->
                  let name =
                    match Env.normalize_module_path None env path with
                    | path -> Path.name path
                    | exception Not_found -> Path.name path
                  in
                  Subst.add_module p path Subst.identity
                  |> Subst.add_item_name (Ident.name p) name
            in
            Subst.modtype (Rescope scope) subst mty_res
        | None ->
            let env, nondep_mty =
              match param with
              | None -> env, mty_res
              | Some param ->
                  let env =
                    Env.add_module ~arg:true param Mp_present arg.mod_type env
                  in
                  check_well_formed_module env app_loc
                    "the signature of this functor application" mty_res;
                  try env, Mtype.nondep_supertype env [param] mty_res
                  with Ctype.Nondep_cannot_erase _ ->
                    let error = Cannot_eliminate_dependency
                                  (Functor_applied, mty_functor) in
                    Error.log_and_raise app_loc env error
            in
            begin match
              Includemod.modtypes ~loc:app_loc ~mark:false env
                mty_res nondep_mty
                ~modes:(Specific ((mm_res, None), mm_res))
            with
            | Tcoerce_none -> ()
            | _ ->
                if !Clflags.ikinds_debug then
                  Format.eprintf
                    "[nondep-supertype] unexpected coercion@;original=%a@;\
                     nondep=%a@."
                    Printtyp.modtype mty_res
                    Printtyp.modtype nondep_mty;
                fatal_error
                  "unexpected coercion from original module type to \
                   nondep_supertype one"
            | exception Includemod.Error _ ->
                if !Clflags.ikinds_debug then
                  Format.eprintf
                    "[nondep-supertype] inclusion failure@;original=%a@;\
                     nondep=%a@."
                    Printtyp.modtype mty_res
                    Printtyp.modtype nondep_mty;
                fatal_error
                  "nondep_supertype not included in original module type"
            end;
            nondep_mty
      in
      check_well_formed_module env apply_loc
        "the signature of this functor application" mty_appl;
      check_curried_application_complete
        ~loc:app_loc ~mty_res:mty_appl ~mode_res:mm_res
        ~mode_arg:(Some mm_param);
      Staticity.submode_err (funct.mod_loc, Functor)
        (With_regionality.proj_monadic Staticity funct_mode)
        (Staticity.of_const ~hint:Template_inst staticity);
      pf_note_application ~funct_body env app_loc (path_of_module funct) kind;
      { mod_desc =
          Tmod_apply
            (funct, arg, coercion,
             functor_application_yielding ~funct_mode
               ~arg_mode:(fst arg.mod_mode),
             staticity);
        mod_type = mty_appl;
        mod_mode = With_regionality.disallow_right mm_res, None;
        mod_env = env;
        mod_attributes = app_attributes;
        mod_loc = app_loc },
      Shape.app ~arg:arg_shape funct_shape
    end
  | Mty_alias path ->
      Error.log_and_raise app_view.f_loc env (Cannot_scrape_alias path)
  | Mty_ident _ | Mty_signature _ | Mty_strengthen _ ->
      let args = List.map simplify_app_summary args in
      let mty_f = md_f.mod_type in
      let app_name = match sfunct.pmod_desc with
        | Pmod_ident l -> Includemod.Named_leftmost_functor l.txt
        | _ -> Includemod.Anonymous_functor
      in
      Includemod.Apply_error.log_and_raise
        { loc=apply_loc;env;app_name;mty_f;args }

and type_open_decl ?used_slot ?toplevel ~funct_body names env sod =
  Builtin_attributes.warning_scope sod.popen_attributes
    (fun () ->
       type_open_decl_aux ?used_slot ?toplevel ~funct_body names env sod
    )

and type_open_decl_aux ?used_slot ?toplevel ~funct_body names env od =
  let loc = od.popen_loc in
  match od.popen_expr.pmod_desc with
  | Pmod_ident lid ->
    let path, (mode, locks), newenv =
      type_open_ ?used_slot ?toplevel od.popen_override env loc lid
    in
    let md = { mod_desc = Tmod_ident (path, lid);
               mod_type = Mty_alias path;
               mod_mode = mode, Some (locks, lid.txt, lid.loc);
               mod_env = env;
               mod_attributes = od.popen_expr.pmod_attributes;
               mod_loc = od.popen_expr.pmod_loc }
    in
    let open_descr = {
      open_expr = md;
      open_bound_items = [];
      open_items_repr = [||];
      open_override = od.popen_override;
      open_env = newenv;
      open_loc = loc;
      open_attributes = od.popen_attributes
    } in
    open_descr, Mode.With_regionality.(max |> disallow_right), [], newenv
  | _ ->
    let md, mod_shape =
      type_module ~strengthen:true ~funct_body None env od.popen_expr
    in
    let mode = mode_without_locks_exn md.mod_mode in
    let scope = Ctype.create_scope () in
    let sg =
      resolve_value_sorts ~why:Module_open ~loc env
        (extract_sig_open env md.mod_loc md.mod_type)
        ~error:(fun unrep -> Unrepresentable_open unrep)
    in
    let sg, newenv = Env.enter_signature ~scope ~mod_shape sg ~mode env in
    let info, visibility =
      match toplevel with
      | Some false | None -> Some `From_open, Hidden
      | Some true -> None, Exported
    in
    Signature_group.iter (Signature_names.check_sig_item ?info names loc) sg;
    let sg =
      List.map (function
        | Sig_value(id, vd, _) -> Sig_value(id, vd, visibility)
        | Sig_type(id, td, rs, _) -> Sig_type(id, td, rs, visibility)
        | Sig_typext(id, ec, et, _) -> Sig_typext(id, ec, et, visibility)
        | Sig_module(id, mp, md, rs, _, ment) ->
            Sig_module(id, mp, md, rs, visibility, ment)
        | Sig_modtype(id, mtd, _) -> Sig_modtype(id, mtd, visibility)
        | Sig_class(id, cd, rs, _) -> Sig_class(id, cd, rs, visibility)
        | Sig_class_type(id, ctd, rs, _) ->
            Sig_class_type(id, ctd, rs, visibility)
        | Sig_jkind(id, jkd, _) -> Sig_jkind(id, jkd, visibility)
      ) sg
    in
    let open_descr = {
      open_expr = md;
      open_bound_items = sg;
      open_items_repr = expect_fixed_representation sg;
      open_override = od.popen_override;
      open_env = newenv;
      open_loc = loc;
      open_attributes = od.popen_attributes
    } in
    open_descr, mode, sg, newenv

and type_structure ?(toplevel = None) ~funct_body anchor env sstr =
  let names = Signature_names.create () in
  let loc_md = location_of_structure sstr in
  let _, md_mode = register_allocation loc_md in

  let type_str_include ~loc env shape_map sincl sig_acc =
    let smodl = sincl.pincl_mod in
    let modl, modl_shape =
      Builtin_attributes.warning_scope sincl.pincl_attributes
        (fun () -> type_module ~strengthen:true ~funct_body None env smodl)
    in
    let scope = Ctype.create_scope () in
    let incl_kind, sg, mode =
      match sincl.pincl_kind with
      | Functor ->
        Language_extension.assert_enabled ~loc Include_functor ();
        let funct_mode = Typedtree.mode_without_locks_exn modl.mod_mode in
        let sg, mode, incl_kind, kind =
          extract_sig_functor_open funct_body env smodl.pmod_loc
            modl.mod_type sig_acc md_mode ~funct_mode
            ~input_repr:(include_functor_input_repr env sig_acc)
        in
        let staticity = Functor_kind.staticity kind in
        Staticity.submode_err (loc, Functor)
          (With_regionality.proj_monadic Staticity funct_mode)
          (Staticity.of_const ~hint:Template_inst staticity);
        begin match incl_kind with
        | Tincl_gen_functor _ when pure_functor_body ~funct_body ->
            impure_functor_body smodl.pmod_loc
              Generative_functor_application
        | Tincl_gen_functor _ | Tincl_functor _ | Tincl_structure -> ()
        end;
        begin match incl_kind with
        | Tincl_gen_functor _ ->
            pf_note_impure ~funct_body env smodl.pmod_loc "generative-app"
        | Tincl_functor _ when not (Functor_kind.is_pure kind) ->
            pf_note_impure ~funct_body env smodl.pmod_loc "include-functor"
        | Tincl_functor _ | Tincl_structure -> ()
        end;
        incl_kind, sg, With_regionality.disallow_right mode
      | Structure ->
        Tincl_structure, extract_sig_open env smodl.pmod_loc modl.mod_type,
          (Typedtree.mode_without_locks_exn modl.mod_mode)
    in
    (* The included items are bound in this structure, so their sorts must be
       known. Why rewrite [sg] in addition to storing the computed sorts in
       [incl_repr]? Because some things in transl (e.g.,
       [extract_free_var_env]) don't check [incl_repr] and expect to find the
       sorts in their environment. *)
    let sg =
      resolve_value_sorts ~why:Module_inclusion ~loc env sg
        ~error:(fun unrep -> Unrepresentable_include unrep)
    in
    (* Rename all identifiers bound by this signature to avoid clashes *)
    let sg, shape, new_env =
      Env.enter_signature_and_shape ~scope ~parent_shape:shape_map
        modl_shape sg ~mode env
    in
    let sg =
      rebase_modalities_sg ~loc:smodl.pmod_loc ~loc_md ~md_mode ~mode sg
    in
    Signature_group.iter (Signature_names.check_sig_item names loc) sg;
    let incl =
      { incl_mod = modl;
        incl_type = sg;
        incl_repr = expect_fixed_representation sg;
        incl_kind;
        incl_attributes = sincl.pincl_attributes;
        incl_loc = sincl.pincl_loc;
      }
    in
    Tstr_include incl, sg, shape, new_env
  in

  let force_toplevel =
    (* A special case is needed for the toplevel:

       - Expressions bound by '_' still escape in the toplevel, because they may
         be printed even though they are not named, and therefore can't be local
    *)
    Option.is_some toplevel
  in

  let type_str_item env shape_map item sig_acc =
    let {pstr_loc = loc; pstr_desc = desc} = mark_pure_structure_item item in
    match desc with
    | Pstr_eval (sexpr, attrs) ->
        let expr, sort =
          (* We could consider allowing [any] here when not in the toplevel,
             though for now the sort is used in the void safety check. *)
          Builtin_attributes.warning_scope attrs
            (fun () -> Typecore.type_representable_expression
                         ~why:Structure_item_expression env sexpr)
        in
        if not (Typecore.is_strictly_pure_value expr) then
          pf_note_impure ~funct_body env expr.exp_loc "eval";
        Tstr_eval (expr, sort, attrs), [], shape_map, env
    | Pstr_value (rec_flag, sdefs) ->
        let type_binding env =
          Typecore.type_binding env Immutable rec_flag ~force_toplevel sdefs
        in
        let type_stateless () =
          let defs, lnewenv = type_binding (stateless_env loc env) in
          let newenv =
            List.fold_left
              (fun newenv id ->
                 let vd, mode = Env.find_value_no_locks_exn id lnewenv in
                 let vd = Subst.Lazy.force_value_description vd in
                 begin match
                   Statefulness.submode
                     (With_regionality.proj_comonadic Statefulness mode)
                     Statefulness.stateless
                 with
                 | Ok () -> ()
                 | Error _ -> raise Exit
                 end;
                 let mode =
                   With_regionality.join
                     [ mode;
                       With_regionality.min_with_monadic Visibility
                         Visibility.immutable ]
                 in
                 Env.add_value
                   ~check:(fun s -> Warnings.Unused_value_declaration s)
                   ~mode id vd newenv)
              env (let_bound_idents defs)
          in
          defs, newenv
        in
        let (defs, newenv) =
          match pf_context ~funct_body with
          | Some info when info.pf_marked || not (pure_functor_body ~funct_body)
            ->
              let impure_vb (defs, _) =
                List.find_opt
                  (fun vb -> not (Typecore.is_strictly_pure_value vb.vb_expr))
                  defs
              in
              let describe ((defs, _) as res) =
                let loc =
                  match impure_vb res with
                  | Some vb -> vb.vb_expr.exp_loc
                  | None -> loc
                in
                loc,
                String.concat "," (List.map Ident.name (let_bound_idents defs))
              in
              pf_type_with_stateless ~info ~env ~reason:"binding" ~describe
                ~normal:(fun () -> type_binding env)
                ~pure:(fun res -> Option.is_none (impure_vb res))
                ~binds:(fun (defs, _) -> let_bound_idents defs <> [])
                ~stateless:type_stateless
          | info_opt ->
              let (defs, _) as res =
                if not (pure_functor_body ~funct_body) then type_binding env
                else begin
                  let check (defs, _) =
                    let is_impure vb =
                      not (Typecore.is_pure_value vb.vb_expr)
                    in
                    match List.find_opt is_impure defs with
                    | None -> Ok ()
                    | Some _ when let_bound_idents defs = [] ->
                        (* No values are bound, so any effects cannot change
                           the resulting module. *)
                        Ok ()
                    | Some impure_vb ->
                        Error (impure_vb, let_bound_idents defs)
                  in
                  type_pure_or_stateless
                    ~keep_normal:
                      (Option.is_some !Clflags.pure_applicative_functors_log)
                    ~normal:(fun () -> type_binding env)
                    ~check ~stateless:type_stateless
                    ~on_impure:(fun (impure_vb, ids) ->
                      let detail =
                        String.concat "," (List.map Ident.name ids)
                      in
                      impure_functor_body ~detail impure_vb.vb_expr.exp_loc
                        Impure_binding)
                    ~on_stateless:(fun (impure_vb, ids) ->
                      let detail =
                        String.concat "," (List.map Ident.name ids)
                      in
                      impure_functor_body ~detail impure_vb.vb_expr.exp_loc
                        Stateless_ok) ()
                end
              in
              (* With -pure-app-funct, record whether an unmarked functor is
                 pure for inference. *)
              if Option.is_some info_opt
              && not (List.for_all
                        (fun vb -> Typecore.is_strictly_pure_value vb.vb_expr)
                        defs)
              then pf_note_impure ~funct_body env loc "binding";
              res
        in
        let defs = match rec_flag with
          | Recursive -> Typecore.annotate_recursive_bindings env defs
          | Nonrecursive -> defs
        in
        (* Note: Env.find_value does not trigger the value_used event. Values
           will be marked as being used during the signature inclusion test. *)
        let items, shape_map =
          List.fold_left
            (fun (acc, shape_map) (id, id_info, zero_alloc) ->
              let zero_alloc =
                (* We only allow "Check" attributes in signatures.  Here we
                   convert "Assume"s in structures to the equivalent "Check" for
                   the signature. *)
                let open Builtin_attributes in
                match[@warning "+9"] Zero_alloc.get zero_alloc with
                | Default_zero_alloc | Check _ -> zero_alloc
                | Assume { strict; arity; partial; loc;
                           never_returns_normally = _;
                           never_raises = _} ->
                  Zero_alloc.create_const
                    (Check { strict; arity; partial; loc; opt = false;
                             custom_error_msg = None; })
                | Ignore_assert_all -> Zero_alloc.default
              in
              let (first_loc, _, _) = List.hd id_info in
              Signature_names.check_value names first_loc id;
              let vd, mode =  Env.find_value_no_locks_exn id newenv in
              let vd = Subst.Lazy.force_value_description vd in
              let pp : Hint.pinpoint = (first_loc, Expression) in
              let modalities =
                infer_modalities pp ~loc_md (Value, id) ~md_mode ~mode
              in
              let vd =
                { vd with
                  val_zero_alloc = zero_alloc;
                  val_modalities = modalities }
              in
              Sig_value(id, vd, Exported) :: acc,
              Shape.Map.add_value shape_map id vd.val_uid
            )
            ([], shape_map)
            (let_bound_idents_with_modes_sorts_and_checks defs)
        in
        Tstr_value(rec_flag, defs),
        List.rev items,
        shape_map,
        newenv
    | Pstr_primitive sdesc ->
        (* external declarations do not support poly_ *)
        assert (not sdesc.pval_poly);
        let (desc, mode, newenv) =
          Typedecl.transl_value_decl env ~modal:Str_primitive
            ~why:Structure_item loc sdesc
        in
        assert (desc.val_val.val_modalities |> Modality.is_undefined);
        let pp : Mode.Hint.pinpoint = (desc.val_loc, Expression) in
        let val_modalities =
          infer_modalities pp ~loc_md (Value, desc.val_id) ~md_mode
            ~mode:(With_regionality.of_const mode)
        in
        let val_val = {desc.val_val with val_modalities} in
        let desc = {desc with val_val} in
        Signature_names.check_value names desc.val_loc desc.val_id;
        Tstr_primitive desc,
        [Sig_value(desc.val_id, desc.val_val, Exported)],
        Shape.Map.add_value shape_map desc.val_id desc.val_val.val_uid,
        newenv
    | Pstr_type (rec_flag, sdecls) ->
        let (decls, newenv, shapes) =
          Typedecl.transl_type_decl env rec_flag sdecls
        in
        List.iter
          Signature_names.(fun td -> check_type names td.typ_loc td.typ_id)
          decls;
        let items = map_rec_type_with_row_types ~rec_flag
          (fun rs info -> Sig_type(info.typ_id, info.typ_type, rs, Exported))
          decls
        in
        let shape_map = List.fold_left2
          (fun map { typ_id; _} shape ->
            Shape.Map.add_type map typ_id shape)
          shape_map
          decls
          shapes
        in
        Tstr_type (rec_flag, decls),
        items,
        shape_map,
        enrich_type_decls anchor decls env newenv
    | Pstr_typext styext ->
        let (tyext, newenv, shapes) =
          Typedecl.transl_type_extension true env loc styext
        in
        let constructors = tyext.tyext_constructors in
        if pure_functor_body ~funct_body then
          List.iter
            (fun ext ->
               match ext.ext_kind with
               | Text_decl _ ->
                   impure_functor_body ext.ext_loc
                     Generative_extension_constructor
               | Text_rebind _ -> ())
            constructors;
        List.iter
          (fun ext ->
             match ext.ext_kind with
             | Text_decl _ ->
                 pf_note_impure ~funct_body env ext.ext_loc "extension"
             | Text_rebind _ -> ())
          constructors;
        let shape_map = List.fold_left2 (fun shape_map ext shape ->
            Signature_names.check_typext names ext.ext_loc ext.ext_id;
            Shape.Map.add_extcons shape_map ext.ext_id shape
          ) shape_map constructors shapes
        in
        (Tstr_typext tyext,
         map_ext
           (fun es ext -> Sig_typext(ext.ext_id, ext.ext_type, es, Exported))
           constructors,
        shape_map,
         newenv)
    | Pstr_exception sext ->
        let (ext, newenv, shape) = Typedecl.transl_type_exception env sext in
        let constructor = ext.tyexn_constructor in
        begin match constructor.ext_kind with
        | Text_decl _ when pure_functor_body ~funct_body ->
            impure_functor_body constructor.ext_loc
              Generative_extension_constructor
        | Text_decl _ | Text_rebind _ -> ()
        end;
        begin match constructor.ext_kind with
        | Text_decl _ ->
            pf_note_impure ~funct_body env constructor.ext_loc "extension"
        | Text_rebind _ -> ()
        end;
        Signature_names.check_typext names constructor.ext_loc
          constructor.ext_id;
        Tstr_exception ext,
        [Sig_typext(constructor.ext_id,
                    constructor.ext_type,
                    Text_exception,
                    Exported)],
        Shape.Map.add_extcons shape_map
          constructor.ext_id
          shape,
        newenv
    | Pstr_module {pmb_name = name; pmb_expr = smodl; pmb_attributes = attrs;
                   pmb_loc;
                  } ->
        let outer_scope = Ctype.get_current_level () in
        let scope = Ctype.create_scope () in
        let modl, md_shape =
          Builtin_attributes.warning_scope attrs
            (fun () ->
               type_module ~alias:true ~strengthen:true ~funct_body
                 (anchor_submodule name.txt anchor) env smodl
            )
        in
        let pres =
          match modl.mod_type with
          | Mty_alias _ -> Mp_absent
          | _ -> Mp_present
        in
        let md_uid = Uid.mk ~current_unit:(Env.get_current_unit ()) in
        let mode = mode_without_locks_exn modl.mod_mode in
        let md =
          { md_type = enrich_module_type anchor name.txt modl.mod_type env;
            md_modalities = Modality.undefined;
            md_attributes = attrs;
            md_loc = pmb_loc;
            md_uid;
          }
        in
        let md_shape = Shape.set_uid_if_none md_shape md_uid in
        record_impure_functor_uid modl md_uid name.txt pmb_loc;
        record_functor_impl_uid modl md_uid;
        log_functor_def smodl md_uid;
        log_pure_functor_def ~name:name.txt smodl modl md_uid pmb_loc;
        if count_functor_params_mexp smodl > 0 then
          log_pure_functor_own_applications env md_uid
            (let rec strip m =
               match m.mod_desc with
               | Tmod_constraint (m, _, _, _) -> strip m
               | _ -> m
             in
             (strip modl).mod_type);
        Typecore.lower_nongen loc env outer_scope md.md_type;
        let id, newenv, sg =
          match name.txt with
          | None -> None, env, []
          | Some name ->
            let id, e = Env.enter_module_declaration
              ~scope ~shape:md_shape name pres md ~mode env
            in
            Signature_names.check_module names pmb_loc id;
            let pp : Mode.Hint.pinpoint = (modl.mod_loc, Module) in
            let md_modalities =
              infer_modalities pp ~loc_md (Module, id) ~md_mode ~mode
            in
            Some id, e,
            [Sig_module(id, pres,
                        {md_type = modl.mod_type;
                         md_modalities;
                         md_attributes = attrs;
                         md_loc = pmb_loc;
                         md_uid;
                        }, Trec_not, Exported, Mentionable)]
        in
        let shape_map = match id with
          | Some id -> Shape.Map.add_module shape_map id md_shape
          | None -> shape_map
        in
        Tstr_module {mb_id=id; mb_name=name; mb_uid = md.md_uid;
                     mb_expr=modl; mb_presence=pres; mb_attributes=attrs;
                     mb_loc=pmb_loc; },
        sg,
        shape_map,
        newenv
    | Pstr_recmodule sbind ->
        let sbind =
          List.map
            (function
              | {pmb_name = name;
                 pmb_expr = {pmod_desc=Pmod_constraint(expr, Some typ, mode)};
                 pmb_attributes = attrs;
                 pmb_loc = loc;
                } ->
                  name, typ, mode, expr, attrs, loc
              | mb ->
                  Error.log_and_raise mb.pmb_expr.pmod_loc env
                    Recursive_module_require_explicit_type
            )
            sbind
        in
        let (decls, newenv) =
          transl_recmodule_modtypes env
            ~sig_modalities:Mode.Modality.Const.id
            ~md_mode:With_regionality.Const.legacy
            (List.map (fun (name, smty, smode, _smodl, attrs, loc) ->
                 ({pmd_name=name; pmd_type=smty;
                   pmd_attributes=attrs; pmd_loc=loc; pmd_modalities=[]}
                  , Some smode)) sbind
            ) in
        List.iter
          (fun (md, _, _, _) ->
             Option.iter Signature_names.(check_module names md.md_loc) md.md_id
          ) decls;
        let bindings1 =
          List.map2
            (fun ({md_id=id; md_type=mty}, mode, uid, _prev_shape)
                 (name, _, _, smodl, attrs, loc) ->
               let modl, shape =
                 Builtin_attributes.warning_scope attrs
                   (fun () ->
                      type_module ~strengthen:true ~funct_body
                        (anchor_recmodule id) newenv smodl
                   )
               in
               let mty' =
                 enrich_module_type anchor name.txt modl.mod_type newenv
               in
               Includemod.modtypes_consistency ~loc:modl.mod_loc newenv
                mty' mty.mty_type;
               (id, name, mty, modl, mty', Option.get mode, attrs, loc, shape,
                uid))
            decls sbind in
        let newenv = (* allow aliasing recursive modules from outside *)
          List.fold_left
            (fun env (id_opt, _, mty, _, _, mode, attrs, loc, shape, uid) ->
               match id_opt with
               | None -> env
               | Some id ->
                   let mdecl =
                     {
                       md_type = mty.mty_type;
                       md_modalities = Modality.undefined;
                       md_attributes = attrs;
                       md_loc = loc;
                       md_uid = uid;
                     }
                   in
                   Env.add_module_declaration ~check:true
                     ~ment:Mentionable ~shape
                     id Mp_present mdecl ~mode:mode.mode_modes env
            )
            env bindings1
        in
        let bindings2 =
          check_recmodule_inclusion newenv bindings1 in
        let mbs =
          List.filter_map (fun (mb, shape, uid) ->
            Option.map (fun id -> id, mb, uid, shape)  mb.mb_id
          ) bindings2
        in
        let shape_map =
          List.fold_left (fun map (id, _mb, _uid, shape) ->
            Shape.Map.add_module map id shape
          ) shape_map mbs
        in
        Tstr_recmodule (List.map (fun (mb, _, _) -> mb) bindings2),
        map_rec (fun rs (id, mb, uid, _shape) ->
            let mode = mode_without_locks_exn mb.mb_expr.mod_mode in
            let pp : Mode.Hint.pinpoint = (mb.mb_expr.mod_loc, Module) in
            let md_modalities =
              infer_modalities pp ~loc_md (Module, id) ~md_mode ~mode
            in
            Sig_module(id, Mp_present, {
                md_type=mb.mb_expr.mod_type;
                md_modalities;
                md_attributes=mb.mb_attributes;
                md_loc=mb.mb_loc;
                md_uid = uid;
              }, rs, Exported, Mentionable))
           mbs [],
        shape_map,
        newenv
    | Pstr_modtype pmtd ->
        (* check that it is non-abstract *)
        let newenv, mtd, decl = transl_modtype_decl env pmtd in
        Signature_names.check_modtype names pmtd.pmtd_loc mtd.mtd_id;
        let id = mtd.mtd_id in
        let map = Shape.Map.add_module_type shape_map id decl.mtd_uid in
        Tstr_modtype mtd, [Sig_modtype (id, decl, Exported)], map, newenv
    | Pstr_open sod ->
        let toplevel = Option.is_some toplevel in
        let (od, mode, sg, newenv) =
          type_open_decl ~toplevel ~funct_body names env sod
        in
        let sg =
          rebase_modalities_sg ~loc:sod.popen_expr.pmod_loc ~loc_md
            ~md_mode ~mode sg
        in
        Tstr_open od, sg, shape_map, newenv
    | Pstr_class cl ->
        let (classes, new_env) = Typeclass.class_declarations env cl in
        if pure_functor_body ~funct_body
        || Option.is_some (pf_context ~funct_body) then
          List.iter
            (fun (cls : _ Typeclass.class_info) ->
               let rec is_pure (cexp : class_expr) =
                 match cexp.cl_desc with
                 | Tcl_ident _ | Tcl_structure _ | Tcl_fun _ -> true
                 | Tcl_apply _ -> false
                 | Tcl_let (_, vbs, _, cexp) ->
                     List.for_all
                       (fun vb -> Typecore.is_pure_value vb.vb_expr) vbs
                     && is_pure cexp
                 | Tcl_constraint (cexp, _, _, _, _)
                 | Tcl_open (_, cexp) -> is_pure cexp
               in
               let decl = cls.cls_info in
               if not (is_pure decl.ci_expr) then begin
                 pf_note_impure ~funct_body env decl.ci_loc "class";
                 if pure_functor_body ~funct_body then
                   impure_functor_body decl.ci_loc Impure_class
               end)
            classes;
        let first_id, first_loc =
          classes
          |> List.hd
          |> fun (cls : _ Typeclass.class_info) ->
              cls.cls_id, cls.cls_decl.cty_loc
        in
        let mode =
          apply_is_contained_by ~loc_md (Class, first_id)
            ~modalities:Types.class_modality md_mode
        in
        With_regionality.submode_err (first_loc, Class) Types.class_mode mode;
        let shape_map = List.fold_left (fun acc cls ->
            let open Typeclass in
            let loc = cls.cls_id_loc.Location.loc in
            Signature_names.check_class names loc cls.cls_id;
            Signature_names.check_class_type names loc cls.cls_ty_id;
            Signature_names.check_type names loc cls.cls_obj_id;
            let uid = cls.cls_decl.cty_uid in
            let map f id v acc = f acc id v in
            map Shape.Map.add_class cls.cls_id uid acc
            |> map Shape.Map.add_class_type cls.cls_ty_id uid
            |> map Shape.Map.add_type cls.cls_obj_id (Shape.leaf uid)
          ) shape_map classes
        in
        Tstr_class
          (List.map (fun cls ->
               (cls.Typeclass.cls_info,
                cls.Typeclass.cls_pub_methods)) classes),
        List.flatten
          (map_rec
            (fun rs cls ->
              let open Typeclass in
              [Sig_class(cls.cls_id, cls.cls_decl, rs, Exported);
               Sig_class_type(cls.cls_ty_id, cls.cls_ty_decl, rs, Exported);
               Sig_type(cls.cls_obj_id, cls.cls_obj_abbr, rs, Exported)
              ])
             classes []),
        shape_map,
        new_env
    | Pstr_class_type cl ->
        let (classes, new_env) = Typeclass.class_type_declarations env cl in
        let shape_map = List.fold_left (fun acc decl ->
            let open Typeclass in
            let loc = decl.clsty_id_loc.Location.loc in
            Signature_names.check_class_type names loc decl.clsty_ty_id;
            Signature_names.check_type names loc decl.clsty_obj_id;
            let uid = decl.clsty_ty_decl.clty_uid in
            let map f id v acc = f acc id v in
            map Shape.Map.add_class_type decl.clsty_ty_id uid acc
            |> map Shape.Map.add_type decl.clsty_obj_id (Shape.leaf uid)
          ) shape_map classes
        in
        Tstr_class_type
          (List.map (fun cl ->
               (cl.Typeclass.clsty_ty_id,
                cl.Typeclass.clsty_id_loc,
                cl.Typeclass.clsty_info)) classes),
        List.flatten
          (map_rec
             (fun rs decl ->
                let open Typeclass in
                [Sig_class_type(decl.clsty_ty_id, decl.clsty_ty_decl, rs,
                                Exported);
                 Sig_type(decl.clsty_obj_id, decl.clsty_obj_abbr, rs, Exported);
                ])
             classes []),
        shape_map,
        new_env
    | Pstr_include sincl ->
        type_str_include ~loc env shape_map sincl sig_acc
    | Pstr_extension (ext, _attrs) ->
        raise (Error_forward (Builtin_attributes.error_of_extension ext))
    | Pstr_attribute x ->
        Builtin_attributes.parse_standard_implementation_attributes x;
        let new_env =
          add_implicit_jkinds env
            (Builtin_attributes.get_implicit_jkind_attr x)
        in
        Tstr_attribute x, [], shape_map, new_env
    | Pstr_jkind x ->
        let id, env, decl = Typedecl.transl_jkind_decl env x in
        Signature_names.check_jkind names decl.jkind_loc decl.jkind_id;
        let shape_map =
          Shape.Map.add_jkind shape_map id decl.jkind_jkind.jkind_uid
        in
        let item = Sig_jkind(id, decl.jkind_jkind, Exported) in
        Tstr_jkind decl, [item], shape_map, env
    | Pstr_law _ ->
        Error.log_and_raise loc env Laws_not_supported
  in
  let toplevel_sig = Option.value toplevel ~default:[] in
  let rec type_struct env shape_map sstr str_acc sig_acc
      sig_acc_include_functor =
    match sstr with
    | [] ->
        (List.rev str_acc, List.rev sig_acc, shape_map, env)
    | item :: srem -> begin
        let previous_saved_types = Cmt_format.get_saved_types () in
        match type_str_item env shape_map item sig_acc_include_functor with
        | desc, sg, shape_map, new_env ->
            let str =
              { str_desc = desc; str_loc = item.pstr_loc; str_env = env }
            in
            Cmt_format.set_saved_types
              (Cmt_format.Partial_structure_item str :: previous_saved_types);
            type_struct new_env shape_map srem (str :: str_acc)
              (List.rev_append sg sig_acc)
              (List.rev_append sg sig_acc_include_functor)
        | exception exn when
            !Clflags.typing_recovery && Typing_recovery.is_recoverable exn ->
            type_struct env shape_map srem str_acc sig_acc
              sig_acc_include_functor
      end
  in
  let delayed () =
    let (items, sg, shape_map, final_env) =
      type_struct env Shape.Map.empty sstr [] [] toplevel_sig
    in
    let str = { str_items = items; str_type = sg; str_final_env = final_env } in
    str, sg, md_mode, names, Shape.str shape_map, final_env
  in
  Typing_recovery_state.with_saved_types
    ~save_part:(fun (str,_,_,_,_, _) -> Cmt_format.Partial_structure str)
    (fun () ->
       if Option.is_some toplevel then delayed ()
       else Builtin_attributes.warning_scope [] delayed)

(* The toplevel will print some types not present in the signature *)
let remove_mode_and_jkind_variables_for_toplevel str =
  match str.str_items with
  | [{ str_desc =
         ( Tstr_eval (exp, _, _)
         | Tstr_value (Nonrecursive,
                       [{vb_pat = {pat_desc=Tpat_any};
                         vb_expr = exp}])) }] ->
     (* These types are printed by the toplevel,
        even though they do not appear in sg *)
     Mode.With_locality.with_zap_scope
       (fun ~zap_scope ->
          Ctype.remove_mode_and_jkind_variables ~zap_scope exp.exp_type)
  | _ -> ()

let type_toplevel_phrase env sig_acc s =
  Env.reset_required_globals ();
  Env.reset_probes ();
  Typecore.reset_allocations ();
  let (str, sg, mode, to_remove_from_sg, shape, env) =
    type_structure ~toplevel:(Some sig_acc) ~funct_body:false None env s in
  With_regionality.submode_err (Location.none, Structure) mode toplevel_mode;
  remove_mode_and_jkind_variables env sg;
  remove_mode_and_jkind_variables_for_toplevel str;
  Typecore.optimise_allocations ();
  (str, sg, to_remove_from_sg, shape, env)

let type_module_alias env smod =
  type_module_maybe_hold_locks ~alias:true ~hold_locks:true ~strengthen:true
    ~funct_body:false None env smod

let type_module =
  type_module ~strengthen:true ~funct_body:false None
let type_module_maybe_hold_locks =
  type_module_maybe_hold_locks ~strengthen:true ~funct_body:false None
let type_structure =
  type_structure ~funct_body:false None

(* Normalize types in a signature *)

let rec normalize_modtype = function
    Mty_ident _
  | Mty_alias _ -> ()
  | Mty_signature sg -> normalize_signature sg
  | Mty_functor(_param, body, _, _) -> normalize_modtype body
  | Mty_strengthen (mty,_,_) -> normalize_modtype mty

and normalize_signature sg = List.iter normalize_signature_item sg

and normalize_signature_item = function
    Sig_value(_id, desc, _) -> Ctype.normalize_type desc.val_type
  | Sig_module(_id, _, md, _, _, _) -> normalize_modtype md.md_type
  | _ -> ()

(* Extract the module type of a module expression *)

let type_module_type_of env smod =
  let remove_aliases = has_remove_aliases_attribute smod.pmod_attributes in
  let tmty, skip_nongen_check =
    match smod.pmod_desc with
    | Pmod_ident lid -> (* turn off strengthening in this case *)
        let path, md, (mode, locks) =
          Env.lookup_module ~loc:smod.pmod_loc lid.txt env
        in
        let skip_nongen_check =
          List.for_all Ident.is_global (Path.heads path)
        in
          { mod_desc = Tmod_ident (path, lid);
            mod_type = md.md_type;
            mod_mode = mode, Some (locks, lid.txt, lid.loc);
            mod_env = env;
            mod_attributes = smod.pmod_attributes;
            mod_loc = smod.pmod_loc },
          skip_nongen_check
    | _ ->
        let me, _shape = type_module env smod in
        me, false
  in
  let mty = Mtype.scrape_for_type_of ~remove_aliases env tmty.mod_type in
  (* PR#5036: must not contain non-generalized type variables *)
  if not skip_nongen_check then
    Mode.With_locality.with_zap_scope (fun ~zap_scope ->
       check_nongen_modtype ~zap_scope env smod.pmod_loc mty);
  let zap_modality = Ctype.zap_modalities_to_floor_if_modes_enabled_at Stable in
  let mty =
    remove_modality_and_zero_alloc_variables_mty env ~zap_modality mty
  in
  tmty, mty

(* For Typecore *)

(* Graft a longident onto a path *)
let rec extend_path path =
  fun lid ->
    match lid with
    | Lident name -> Pdot(path, name)
    | Ldot({ txt = m; _ }, { txt = name; _ }) -> Pdot(extend_path path m, name)
    | Lapply _ -> assert false

(* Lookup a type's longident within a signature *)
let lookup_type_in_sig sg =
  let types, modules =
    List.fold_left
      (fun acc item ->
         match item with
         | Sig_type(id, _, _, _) ->
             let types, modules = acc in
             let types = String.Map.add (Ident.name id) id types in
             types, modules
         | Sig_module(id, _, _, _, _, _) ->
             let types, modules = acc in
             let modules = String.Map.add (Ident.name id) id modules in
             types, modules
         | _ -> acc)
      (String.Map.empty, String.Map.empty) sg
  in
  let rec module_path = function
    | Lident name -> Pident (String.Map.find name modules)
    | Ldot({ txt = m; _ }, { txt = name; _ }) -> Pdot(module_path m, name)
    | Lapply _ -> assert false
  in
  fun lid ->
    match lid with
    | Lident name -> Pident (String.Map.find name types)
    | Ldot({ txt = m; _ }, { txt = name; _ }) -> Pdot(module_path m, name)
    | Lapply _ -> assert false

let type_package env m pack =
  (* Same as Pexp_letmodule *)
  (* remember original level *)
  let outer_scope = Ctype.get_current_level () in
  let modl, scope =
    Typetexp.TyVarEnv.with_local_scope begin fun () ->
      (* type the module and create a scope in a raised level *)
      Ctype.with_local_level begin fun () ->
        let modl, _mod_shape =
          type_module_maybe_hold_locks ~hold_locks:true env m
        in
        let scope = Ctype.create_scope () in
        modl, scope
      end
    end
  in
  Typecore.lower_nongen modl.mod_loc env outer_scope modl.mod_type;
  let fl', env =
    match pack.pack_cstrs with
    | [] -> [], env
    | fl ->
      let type_path, env =
        match modl.mod_desc with
        | Tmod_ident (mp,_)
        | Tmod_constraint
            ({mod_desc=Tmod_ident (mp,_)}, _, Tmodtype_implicit, _) ->
          (* We special case these because interactions between
             strengthening of module types and packages can cause
             spurious escape errors. See examples from PR#6982 in the
             testsuite. This can be removed when such issues are
             fixed. *)
          extend_path mp, env
        | _ ->
          let sg = extract_sig_open env modl.mod_loc modl.mod_type in
          let sg, env = Env.enter_signature ~scope sg env in
          lookup_type_in_sig sg, env
      in
      let fl' =
        List.fold_right
          (fun (lid, _t) fl ->
             match type_path (Longident.unflatten lid |> Option.get) with
             | exception Not_found -> fl
             | path -> begin
                 match Env.find_type path env with
                 | exception Not_found -> fl
                 | decl ->
                     if decl.type_arity > 0 then begin
                       fl
                     end else begin
                       let t = Btype.newgenty (Tconstr (path,[],ref Mnil)) in
                       (lid, t) :: fl
                     end
               end)
          fl []
      in
      fl', env
  in
  let mty =
    if pack.pack_cstrs = [] then (Mty_ident pack.pack_path)
    else modtype_of_package env modl.mod_loc {pack with pack_cstrs = fl'}
  in
  List.iter
    (fun (n, ty) ->
      try Ctype.unify env ty
            (Ctype.newvar (Jkind.Builtin.any ~why:Dummy_jkind))
      with Ctype.Unify _ ->
        let lid = Longident.unflatten n |> Option.get in
        Error.log_and_raise modl.mod_loc env (Scoping_pack (lid,ty)))
    fl';
  let _, mode = register_allocation modl.mod_loc in
  let modl =
    wrap_constraint_package env true modl mty mode Tmodtype_implicit
  in
  modl, {pack with pack_cstrs = fl'}

(* Fill in the forward declarations *)

let type_open_decl ?used_slot env od =
  let od, _, _, env =
    type_open_decl ?used_slot ?toplevel:None ~funct_body:false
      (Signature_names.create ()) env od
  in
  od, env

let type_open_descr ?used_slot env od =
  type_open_descr ?used_slot ?toplevel:None env od

let type_open_ ?used_slot ?toplevel ovf env loc lid =
  let path, _, newenv = type_open_ ?used_slot ?toplevel ovf env loc lid in
  path, newenv

let () =
  Typecore.type_module := type_module_alias;
  Typetexp.transl_modtype_longident := transl_modtype_longident;
  Typetexp.transl_modtype := transl_modtype ?md_mode:None;
  Typecore.type_open := type_open_ ?toplevel:None;
  Typetexp.type_open := type_open_ ?toplevel:None;
  Typecore.type_open_decl := type_open_decl;
  Typecore.type_package := type_package;
  Typeclass.type_open_descr := type_open_descr;
  type_module_type_of_fwd := type_module_type_of


(* Typecheck an implementation file *)

let gen_annot target annots =
  let annot = Unit_info.annot target in
  Cmt2annot.gen_annot (Some (Unit_info.Artifact.filename annot))
    ~sourcefile:(Unit_info.Artifact.original_source_file annot)
    ~use_summaries:false
    annots

let cms_register_toplevel_attributes ~sourcefile ~uid ~f ast =
  (* Cms files do not store the typetree. This can be a problem for Merlin as
    it uses attributes - which is why we manually construct a mapping from uid
    to attributes while typing.
    Generally `Pstr_attribute` and `Psig_attribute` are not needed by Merlin,
    except if it is the first element of the compilation unit structure or
    signature. *)
  let attr =
    match ast with
    | x :: _ -> f x
    | [] -> None
  in
  match attr with
  | None -> ()
  | Some attr ->
    Cms_format.register_toplevel_attributes uid
      ~loc:(Location.in_file sourcefile)
      ~attributes:[ attr ]

let cms_register_toplevel_struct_attributes ~sourcefile ~uid ast =
  cms_register_toplevel_attributes ~sourcefile ~uid ast
      ~f:(function
        | { pstr_desc = Pstr_attribute attr; _ }  -> Some attr
        | _ -> None)

let staticity_of_modalities (modalities : Typedtree.modalities) =
  if List.exists (fun { Location.txt = atom; _ } ->
    match atom with
    | Mode.Modality.Atom (Monadic Staticity, _) -> true
    | _ -> false)
    modalities.moda_desc
  then Staticity.Static
  else Staticity.Dynamic

let resolve_argument_sorts env sourcefile actual_sig arg_module_opt =
  match arg_module_opt with
  | None -> actual_sig
  | Some param ->
      resolve_value_sorts ~why:Module_argument
        ~loc:(Location.in_file sourcefile) env actual_sig
        ~error:(fun unrep -> Unrepresentable_argument (param, unrep))

let check_argument_type_if_given env sourcefile ~actual_staticity actual_sig
      arg_module_opt =
  match arg_module_opt with
  | None -> None
  | Some arg_param ->
      (* CR-soon zqian: this conversion will not be needed once
         [Global_module.Parameter_name.t] is an alias of
         [Compilation_unit.Name.t]. *)
      let arg_import =
        Compilation_unit.Name.of_parameter_name arg_param
      in
      (* CR lmaurer: This "look for known name in path" code is duplicated
         all over the place. *)
      let basename = arg_import |> Compilation_unit.Name.to_string in
      let arg_filename =
        try
          Load_path.find_normalized (basename ^ ".cmi")
        with Not_found ->
          Error.log_and_raise Location.none Env.empty
            (Cannot_find_argument_type arg_param)
      in
      let for_pack_prefix =
        (* Packed modules can't be arguments *)
        Compilation_unit.Prefix.empty
      in
      let arg_cmi =
        Unit_info.Artifact.from_filename ~for_pack_prefix arg_filename
      in
      let arg_module = Global_module.Name.of_parameter_name arg_param in
      let arg_sig, arg_staticity = Env.read_signature arg_import arg_cmi in
      if not (Env.is_parameter_unit arg_module) then
        Error.log_and_raise Location.none env
          (Argument_for_non_parameter (arg_module, arg_filename));
      let modes =
        Includecore.Specific
          ((Persistent_env.mode_pers_mod actual_staticity, None),
           Persistent_env.mode_pers_mod arg_staticity)
      in
      let coercion =
        Includemod.compunit_as_argument
          env sourcefile ~modes actual_sig arg_filename arg_sig
      in
      Some { ai_signature = arg_sig;
             ai_coercion_from_primary = coercion;
           }

let arg_signature sg ~param : Types.arg_signature =
  (* The argument block is appended after the signature's runtime fields;
     must agree with [Translmod.add_arg_block_to_module_block]. *)
  { arg_param = param;
    arg_block_idx = Array.length (expect_fixed_representation sg) }

let collect_recovery_errors unit exn_list =
  let error_list =
    List.fold_right (fun exn set ->
        match Location.error_of_exn exn with
        | Some (`Ok error) -> Typing_recovery.Error_set.add error set
        | Some `Already_displayed
        | None -> set
      ) exn_list (Typing_recovery.Error_set.empty)
  in
  (* In recovery mode, he location should point to the actual input file
     rather than the pretty source name for humans (since the goal of
     the recovery is to be instrumented by Merlin). *)
  raise
    (Errors (Location.in_file
               (Unit_info.raw_source_file unit), error_list))

let type_implementation_ target modulename initial_env ast =
  let sourcefile = Unit_info.original_source_file target in
  let error e =
    Error.log_and_raise
      (Location.in_file sourcefile) initial_env e
  in
  let save_cmt_and_cms target annots initial_env cmi shape =
      let decl_deps =
        (* This is cleared after saving the cmt so we have to save is before *)
        Cmt_format.get_declaration_dependencies ()
      in
    Cmt_format.save_cmt (Unit_info.cmt target) modulename
      annots initial_env cmi shape;
    Cms_format.save_cms (Unit_info.cms target) modulename
      annots initial_env shape decl_deps;
    gen_annot target annots;
  in
  Cmt_format.clear ();
  Misc.try_finally (fun () ->
      Typecore.reset_delayed_checks ();
      Typecore.reset_allocations ();
      Env.reset_required_globals ();
      Env.reset_probes ();
      if !Clflags.print_types then (* #7656 *)
        ignore @@ Warnings.parse_options false "-32-34-37-38-60-191";
      if !Clflags.as_parameter then
        error Cannot_compile_implementation_as_parameter;
      let delayed () =
        Profile.record_call "infer" (fun () -> type_structure initial_env ast)
      in
      let (str, sg, mode, names, shape, finalenv) =
        if !Clflags.typing_recovery then
          let caught = ref [] in
          let result = Typing_recovery.catch_errors caught delayed
          in match !caught with
          | [] -> result
          | exn_list -> collect_recovery_errors target exn_list
        else delayed ()
      in
      With_regionality.submode_err (Location.in_file sourcefile, Structure)
        mode (Persistent_env.mode_pers_mod Dynamic);
      let uid = Uid.of_compilation_unit_id modulename in
      let shape = Shape.set_uid_if_none shape uid in
      if !Clflags.binary_annotations_cms then
        cms_register_toplevel_struct_attributes ~sourcefile ~uid ast;
      let simple_sg = Signature_names.simplify finalenv names sg in
      if !Clflags.print_types then begin
        let simple_sg =
          remove_inference_variables_for_printing finalenv simple_sg
        in
        Typecore.force_delayed_checks ();
        Mode.erase_hints ();
        Typecore.optimise_allocations ();
        let shape = Shape_reduce.local_reduce Env.empty shape in
        Printtyp.wrap_printing_env ~error:false initial_env
          Format.(fun () -> fprintf std_formatter "%a@."
              (Printtyp.printed_signature sourcefile)
              simple_sg
          );
        gen_annot target (Cmt_format.Implementation str);
        { structure = str;
          coercion = Tcoerce_none;
          shape;
          signature = simple_sg;
          argument_interface = None;
        } (* result is ignored by Compile.implementation *)
      end else begin
        let arg_type =
          !Clflags.as_argument_for
          |> Option.map Global_module.Parameter_name.of_string
        in
        let cu_name = Compilation_unit.name modulename in
        let basename = cu_name |> Compilation_unit.Name.to_string in
        let source_intf = Unit_info.mli_from_source target in
        let static_attribute =
          Builtin_attributes.static_attribute_of_str ast
        in
        if !Clflags.cmi_file <> None
        || Sys.file_exists source_intf then begin
          let for_pack_prefix = Compilation_unit.for_pack_prefix modulename in
          let compiled_intf_file =
            match !Clflags.cmi_file with
            | Some cmi_file ->
              Unit_info.Artifact.from_filename ~for_pack_prefix cmi_file
            | None ->
              let cmi_file =
                try
                  Load_path.find_normalized (basename ^ ".cmi")
                with Not_found ->
                  Error.log_and_raise
                    (Location.in_file sourcefile)
                    Env.empty
                    (Interface_not_compiled source_intf)
              in
              Unit_info.Artifact.from_filename ~for_pack_prefix cmi_file
          in
          (* We use pre-5.2 behaviour as regards which interface-related file
             is reported in error messages. *)
          let compiled_intf_file_name =
            Unit_info.Artifact.filename compiled_intf_file
          in
          let dclsig, staticity =
            Env.read_signature cu_name compiled_intf_file
          in
          (* If the unit has [[@@@static]] but the interface is dynamic, then we
             issue a misplaced attribute warning.

             Even though the attribute is intended for [.mli]-less [.ml] files,
             an [.ml] may still be compiled against the [.cmi] for its own
             inferred signature, so we don't warn if the staticity agrees. *)
          (match static_attribute, staticity with
           | None, _ | Some _, Staticity.Static -> ()
           | Some loc, Staticity.Dynamic ->
             Location.prerr_warning loc
               (Warnings.Misplaced_attribute "static"));
          let { Persistent_env.imp_is_param; imp_arg_signature; _ } =
            Env.find_import ~chain:[] cu_name
          in
          if imp_is_param then
            error (Cannot_implement_parameter (cu_name, source_intf));
          let arg_type_from_cmi =
            imp_arg_signature
            |> Option.map
                 (fun ({ arg_param; _ } : Types.arg_signature) -> arg_param)
          in
          if not (Option.equal Global_module.Parameter_name.equal
                    arg_type arg_type_from_cmi) then
            error (Inconsistent_argument_types
                     { new_arg_type = arg_type; old_source_file = source_intf;
                       old_arg_type = arg_type_from_cmi });
          let coercion, shape =
            Profile.record_call "check_sig" (fun () ->
              Includemod.compunit
                initial_env ~mark:true sourcefile
                ~modes:(Includecore.Specific
                  ((mode, None),
                   Persistent_env.mode_pers_mod staticity))
                sg compiled_intf_file_name dclsig shape)
          in
          (* Check the _mli_ against the argument type, since the mli determines
             the visible type of the module and that's what needs to conform to
             the argument type.

             This is somewhat redundant with the checking that was done when
             compiling the .mli. However, this isn't just a boolean check - we
             need to get the coercion out. An alternative would be to store the
             coercion in the .cmi if we can sort out the dependency issues
             ([Tcoerce_primitive] is a pain in particular). *)
          let argument_interface =
            check_argument_type_if_given initial_env source_intf
              ~actual_staticity:staticity dclsig arg_type
          in
          Typecore.force_delayed_checks ();
          Mode.erase_hints ();
          Typecore.optimise_allocations ();
          (* It is important to run these checks after the inclusion test above,
             so that value declarations which are not used internally but
             exported are not reported as being unused. *)
          Profile.record_call "save_cmt" (fun () ->
            let shape = Shape_reduce.local_reduce Env.empty shape in
            let annots = Cmt_format.Implementation str in
            save_cmt_and_cms target annots initial_env None (Some shape));
          { structure = str;
            coercion;
            shape;
            signature = dclsig;
            argument_interface;
          }
        end else begin
          Location.prerr_warning
            (Location.in_file sourcefile)
            Warnings.Missing_mli;
          (* [.mli]-less [.ml]s are [static] iff they start with
             [[@@@static]] *)
          let staticity =
            match static_attribute with
            | None -> Staticity.Dynamic
            | Some loc ->
              Language_extension.assert_enabled ~loc Layout_poly
                Language_extension.Alpha;
              Staticity.Static
          in
          let coercion, shape =
            let modes =
              Includecore.Specific
                ((mode, None), Persistent_env.mode_pers_mod staticity)
            in
            Profile.record_call "check_sig" (fun () ->
              Includemod.compunit initial_env ~mark:true sourcefile ~modes
                sg "(inferred signature)" simple_sg shape)
          in
          check_nongen_signature finalenv simple_sg;
          let zap_modality =
            (* Generating [cmi] without [mli]. This [cmi] could be on the RHS of
               inclusion check, so we zap to identity if mode extension is
               disabled. Otherwise, zapping to floor (strongest) is better. *)
            Ctype.zap_modalities_to_floor_if_modes_enabled_at Stable
          in
          let simple_sg =
            remove_modality_and_zero_alloc_variables_sg finalenv ~zap_modality
              simple_sg
          in
          normalize_signature simple_sg;
          let simple_sg =
            resolve_argument_sorts initial_env sourcefile simple_sg arg_type
          in
          let argument_interface =
            check_argument_type_if_given initial_env sourcefile
              ~actual_staticity:staticity simple_sg arg_type
          in
          Typecore.force_delayed_checks ();
          Mode.erase_hints ();
          Typecore.optimise_allocations ();
          (* See comment above. Here the target signature contains all
             the values being exported. We can still capture unused
             declarations like "let x = true;; let x = 1;;", because in this
             case, the inferred signature contains only the last declaration. *)
          let shape = Shape_reduce.local_reduce Env.empty shape in
          let alerts = Builtin_attributes.alerts_of_str ~mark:true ast in
          if not !Clflags.dont_write_files then begin
            let name = Compilation_unit.name modulename in
            let kind =
              Cmi_format.Normal
                { cmi_impl = modulename;
                  cmi_arg_signature =
                    Option.map
                      (fun param -> arg_signature simple_sg ~param)
                      arg_type }
            in
            let cmi =
              Profile.record_call "save_cmi" (fun () ->
                Env.save_signature ~alerts (simple_sg, staticity)
                  name kind (Unit_info.cmi target))
            in
            Profile.record_call "save_cmt" (fun () ->
              let annots = Cmt_format.Implementation str in
              save_cmt_and_cms target annots initial_env (Some cmi) (Some shape));
          end;
          { structure = str;
            coercion;
            shape;
            signature = simple_sg;
            argument_interface
          }
        end
      end
    )
    ~exceptionally:(fun () ->
        Profile.record_call "save_cmt" (fun () ->
          let annots =
            Cmt_format.Partial_implementation
              (Array.of_list (Cmt_format.get_saved_types ()))
          in
          save_cmt_and_cms target annots initial_env None None)
      )


let type_implementation target modulename initial_env ast =
  with_generative_retry ~source:(Unit_info.original_source_file target)
    (fun () -> type_implementation_ target modulename initial_env ast)

let save_signature target modname tsg initial_env cmi =
  let decl_deps =
    (* This is cleared after saving the cmt so we have to save is before *)
    Cmt_format.get_declaration_dependencies ()
  in
  Cmt_format.save_cmt (Unit_info.cmti target) modname
    (Cmt_format.Interface tsg) initial_env (Some cmi) None;
  Cms_format.save_cms  (Unit_info.cmsi target) modname
    (Cmt_format.Interface tsg) initial_env None decl_deps

let cms_register_toplevel_signature_attributes ~sourcefile ~uid ast =
  cms_register_toplevel_attributes ~sourcefile ~uid ast.psg_items
    ~f:(function
        | { psig_desc = Psig_attribute attr; _ } -> Some attr
        | _ -> None)

let type_interface_ target modulename env ast =
  let sourcefile = Unit_info.original_source_file target in
  let error e =
    Error.log_and_raise Location.none Env.empty e
  in
  if !Clflags.as_parameter && Compilation_unit.is_packed modulename then begin
    error Cannot_pack_parameter
  end;
  if !Clflags.as_parameter && !Clflags.parameters <> [] then begin
    error Compiling_as_parameterised_parameter
  end;
  if !Clflags.binary_annotations_cms then begin
    let uid = Shape.Uid.of_compilation_unit_id modulename in
    cms_register_toplevel_signature_attributes ~uid ~sourcefile ast
  end;
  let sg =
    if !Clflags.typing_recovery then
      let caught = ref [] in
      let result =
        Typing_recovery.catch_errors caught
          (fun () ->
            transl_signature
              ~md_mode:With_regionality.Const.legacy
              ~interface_toplevel:true env ast)
      in match !caught with
      | [] -> result
      | exn_list -> collect_recovery_errors target exn_list
    else
      transl_signature
        ~md_mode:With_regionality.Const.legacy
        ~interface_toplevel:true env ast
  in
  let arg_type =
    !Clflags.as_argument_for
    |> Option.map Global_module.Parameter_name.of_string
  in
  let actual_staticity = staticity_of_modalities sg.sig_modalities in
  let sg =
    { sg with
      sig_type = resolve_argument_sorts env sourcefile sg.sig_type arg_type }
  in
  ignore (check_argument_type_if_given env sourcefile ~actual_staticity
            sg.sig_type arg_type
          : Typedtree.argument_interface option);
  sg

(* "Packaging" of several compilation units into one unit
   having them as sub-modules.  *)

(* Build the signature exposed by a [-functorize] bundle. Roughly:

   {[
     module Intf : functor (P1) ... (Pn) -> sig
       module type S = sig
         module M1 : <sig of M1>
         ...
         module Mk : <sig of Mk>
       end
     end
     module Make : functor (P1) ... (Pn) (_ : unit) -> Intf(P1)...(Pn).S
   ]}

   where [P1..Pn] are the bundle's parameters and [M1..Mk] are the bundled
   modules. *)

let type_interface target modulename env ast =
  with_generative_retry ~source:(Unit_info.original_source_file target)
    (fun () -> type_interface_ target modulename env ast)

let functorize_signature ~params ~modules : Types.signature =
  let make_md md_type : Types.module_declaration =
    { md_type;
      md_modalities = Modality.(Const.id |> of_const);
      md_attributes = [];
      md_loc = Location.none;
      md_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
    }
  in
  let wrap_in_named_functor_layers params (body : Types.module_type)
        : Types.module_type =
    List.fold_right
      (fun (p_name, param_id) body ->
        let { Persistent_env.imp_impl; imp_params; imp_raw_sign = swg; _ } =
          Env.find_import ~chain:[]
            (Compilation_unit.Name.of_parameter_name p_name)
        in
        assert (Option.is_none imp_impl);
        assert (List.is_empty imp_params);
        assert (Array.length swg.bound_globals = 0);
        let sign, _ = swg.sign in
        let param_type = Mty_signature (Subst.Lazy.force_signature sign) in
        Mty_functor
          (Named (Some param_id, param_type, With_locality.legacy),
           body,
           With_locality.legacy,
           Functor_kind.dynamic))
      params body
  in
  let body =
    List.map
      (fun (id, ment, sign) ->
        Sig_module
          (id, Mp_present, make_md (Mty_signature sign), Trec_not, Exported,
           ment))
      modules
  in
  let intf_id = Ident.create_local "Intf" in
  let make_id = Ident.create_local "Make" in
  let s_id = Ident.create_local "S" in
  let s_decl : Types.modtype_declaration =
    { mtd_type = Some (Mty_signature body);
      mtd_attributes = [];
      mtd_loc = Location.none;
      mtd_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
    }
  in
  let intf_result = [ Sig_modtype (s_id, s_decl, Exported) ] in
  let intf_mty =
    wrap_in_named_functor_layers params (Mty_signature intf_result)
  in
  (* Fresh idents so [Make]'s binders are distinct from [Intf]'s. *)
  let make_params =
    List.map (fun (p_name, id) -> (p_name, Ident.rename id)) params
  in
  let intf_applied_path =
    List.fold_left
      (fun p (_p_name, arg_id) -> Path.Papply (p, Path.Pident arg_id))
      (Path.Pident intf_id) make_params
  in
  let make_result = Mty_ident (Path.Pdot (intf_applied_path, "S")) in
  let make_with_unit =
    Mty_functor (Unit, make_result, With_locality.legacy, Functor_kind.dynamic)
  in
  let make_mty = wrap_in_named_functor_layers make_params make_with_unit in
  [
    Sig_module (intf_id, Mp_present, make_md intf_mty, Trec_not, Exported,
                Mentionable);
    Sig_module (make_id, Mp_present, make_md make_mty, Trec_not, Exported,
                Mentionable);
  ]

let functorize_interface initial_env ~params ~module_sigs unit_info
      modulename =
  let sg = functorize_signature ~params ~modules:module_sigs in
  Ident.reinit ();
  if not !Clflags.dont_write_files then begin
    let name = Compilation_unit.name modulename in
    let kind =
      Cmi_format.Normal { cmi_impl = modulename; cmi_arg_signature = None }
    in
    let cmi =
      Env.save_signature ~alerts:Misc.Stdlib.String.Map.empty
        (sg, Staticity.Dynamic) name kind (Unit_info.cmi unit_info)
    in
    let decl_deps = Cmt_format.get_declaration_dependencies () in
    Cmt_format.save_cmt (Unit_info.cmti unit_info) modulename
      Cmt_format.Functorize initial_env (Some cmi) None;
    Cms_format.save_cms (Unit_info.cmsi unit_info) modulename
      Cmt_format.Functorize initial_env None decl_deps
  end

let functorize_implementation initial_env ~params ~modules ~module_sigs
      unit_info modulename =
  let sg = functorize_signature ~params ~modules:module_sigs in
  Ident.reinit ();
  if !Clflags.dont_write_files then Tcoerce_none
  else begin
    (* Build cmt/cms artifacts directly via [Artifact.from_filename] so they
       get [raw_source_file = None].  The bundle has no source [.ml]; passing
       the output (the [source_file] [unit_info] was built with) would make
       [save_cmt]/[save_cms] [Digest.file] it, which doesn't exist yet at
       type-check time.  The cmt's [Functorize] binary_annots variant already
       records that this was a functorize output. *)
    let for_pack_prefix = Compilation_unit.for_pack_prefix modulename in
    let target_artifact ext =
      let filename = Unit_info.prefix unit_info ^ ext in
      Unit_info.Artifact.from_filename ~for_pack_prefix filename
    in
    let save_cmt_cms cmi_opt =
      let decl_deps = Cmt_format.get_declaration_dependencies () in
      Cmt_format.save_cmt (target_artifact ".cmt") modulename
        Cmt_format.Functorize initial_env cmi_opt None;
      Cms_format.save_cms (target_artifact ".cms") modulename
        Cmt_format.Functorize initial_env None decl_deps
    in
    match !Clflags.cmi_file with
    | Some cmi_file ->
        let shape =
          let uid = Uid.of_compilation_unit_id modulename in
          List.fold_left
            (fun map gm ->
              let name =
                Global_module.Name.to_string (Global_module.to_name gm)
              in
              let id = Ident.create_persistent name in
              Shape.Map.add_module map id (Shape.for_persistent_unit name))
            Shape.Map.empty modules
          |> Shape.str ~uid
        in
        let cmi_artifact =
          Unit_info.Artifact.from_filename ~for_pack_prefix cmi_file
        in
        let dclsig, staticity =
          Env.read_signature (Compilation_unit.name modulename) cmi_artifact
        in
        let cc, _shape =
          let modes =
            Includecore.Specific
              ((Persistent_env.mode_pers_mod Staticity.Dynamic, None),
               Persistent_env.mode_pers_mod staticity)
          in
          Includemod.compunit initial_env ~mark:true
            "(obtained by functorizing)" ~modes sg cmi_file dclsig shape
        in
        save_cmt_cms None;
        cc
    | None ->
        let name = Compilation_unit.name modulename in
        let kind =
          Cmi_format.Normal { cmi_impl = modulename; cmi_arg_signature = None }
        in
        let cmi =
          Env.save_signature_with_imports ~alerts:Misc.Stdlib.String.Map.empty
            (sg, Staticity.Dynamic) name kind (Unit_info.cmi unit_info)
            (Array.of_list (Env.imports ()))
        in
        save_cmt_cms (Some cmi);
        Tcoerce_none
  end

let package_signatures units =
  let units_with_ids =
    List.map
      (fun (name, sg) ->
        let name = name |> Compilation_unit.Name.to_string in
        let oldid = Ident.create_persistent name in
        let newid = Ident.create_local name in
        (oldid, newid, sg))
      units
  in
  let subst =
    List.fold_left
      (fun acc (oldid, newid, _) ->
        Subst.add_module oldid (Pident newid) acc)
      Subst.identity units_with_ids
  in
  List.map
    (fun (_, newid, sg) ->
      (* This signature won't be used for anything, it'll just be saved in a cmi
         and cmt. *)
      let sg = Subst.signature Make_local subst sg in
      let md =
        { md_type=Mty_signature sg;
          md_modalities=Modality.(Const.id |> of_const);
          md_attributes=[];
          md_loc=Location.none;
          md_uid = Uid.mk ~current_unit:(Env.get_current_unit ());
        }
      in
      Sig_module(newid, Mp_present, md, Trec_not, Exported, Mentionable))
    units_with_ids

let package_units initial_env objfiles target_cmi modulename =
  (* Read the signatures of the units *)
  let units =
    List.map
      (fun f ->
         let for_pack_prefix = Compilation_unit.to_prefix modulename in
         let artifact = Unit_info.Artifact.from_filename ~for_pack_prefix f in
         let modname = Unit_info.Artifact.modname artifact in
         let sg, _ =
           Env.read_signature (Compilation_unit.name modname)
             (Unit_info.companion_cmi artifact)
         in
         if Unit_info.is_cmi artifact &&
            not(Mtype.no_code_needed_sig (Lazy.force Env.initial) sg)
         then
           Error.log_and_raise Location.none Env.empty
             (Implementation_is_required f);
         Compilation_unit.name modname, sg)
      objfiles in
  (* Compute signature of packaged unit *)
  Ident.reinit();
  let sg = package_signatures units in
  (* Compute the shape of the package *)
  let pack_uid = Uid.of_compilation_unit_id modulename in
  let shape =
    List.fold_left (fun map (name, _sg) ->
      let name = Compilation_unit.Name.to_string name in
      let id = Ident.create_persistent name in
      Shape.Map.add_module map id (Shape.for_persistent_unit name)
    ) Shape.Map.empty units
    |> Shape.str ~uid:pack_uid
  in
  (* See if explicit interface is provided *)
  let mli = Unit_info.mli_from_artifact target_cmi in
  if Sys.file_exists mli then begin
    if not (Sys.file_exists @@ Unit_info.Artifact.filename target_cmi) then
        Error.log_or_raise (Location.in_file mli) Env.empty
          (Interface_not_compiled mli);
    let dclsig, staticity =
      Env.read_signature (Compilation_unit.name modulename) target_cmi
    in
    begin match staticity with
    | Dynamic -> ()
    | Static ->
        Error.log_or_raise (Location.in_file mli) Env.empty
          (Pack_interface_is_static mli)
    end;
    let cc, _shape =
      let modes =
        let mode = Persistent_env.mode_pers_mod Dynamic in
        Includecore.Specific ((mode, None), mode)
      in
      Includemod.compunit initial_env ~mark:true
        "(obtained by packing)" ~modes sg mli dclsig shape
    in
    let decl_deps =
      (* This is cleared after saving the cmt so we have to save is before *)
      Cmt_format.get_declaration_dependencies ()
    in
    Cmt_format.save_cmt  (Unit_info.companion_cmt target_cmi) modulename
      (Cmt_format.Packed (sg, objfiles)) initial_env  None (Some shape);
    Cms_format.save_cms  (Unit_info.companion_cms target_cmi) modulename
      (Cmt_format.Packed (sg, objfiles)) initial_env (Some shape) decl_deps;
    cc
  end else begin
    (* Determine imports *)
    let unit_names = List.map fst units in
    let imports =
      List.filter (fun import ->
          let name = Import_info.name import in
          not (List.mem name unit_names))
        (Env.imports()) in
    (* Write packaged signature *)
    if not !Clflags.dont_write_files then begin
      let cmi_arg_signature =
        (* Packs aren't supported as arguments *)
        None
      in
      let name = Compilation_unit.name modulename in
      let kind =
        Cmi_format.Normal { cmi_impl = modulename; cmi_arg_signature }
      in
      let cmi =
        Env.save_signature_with_imports ~alerts:Misc.Stdlib.String.Map.empty
          (sg, Staticity.Dynamic) name kind target_cmi
          (Array.of_list imports)
      in
      let sign =
        let cmi_sign, _ = cmi.Cmi_format.cmi_sign in
        Subst.Lazy.force_signature cmi_sign
      in
      let decl_deps =
        (* This is cleared after saving the cmt so we have to save is before *)
        Cmt_format.get_declaration_dependencies ()
      in
      Cmt_format.save_cmt (Unit_info.companion_cmt target_cmi)  modulename
        (Cmt_format.Packed (sign, objfiles)) initial_env (Some cmi) (Some shape);
      Cms_format.save_cms (Unit_info.companion_cms target_cmi)  modulename
        (Cmt_format.Packed (sign, objfiles)) initial_env (Some shape) decl_deps;
    end;
    Tcoerce_none
  end


(* Error report *)
open Printtyp.Doc

(* A heuristic used in nondep errors: the input describes a declaration
   that has made invalid, and this says what about it is now invalid. *)
let invalid_part_of_user_kind : Sig_component_kind.t -> string  = function
  | Type -> "kind"
  | Jkind -> "definition"
  | ( Value | Constructor | Label | Unboxed_label | Module | Module_type
    | Extension_constructor | Class | Class_type ) ->
    "type"

let unrepresentable_item_msg env
      ({ item; item_desc; item_type; violation } : Env.unrepresentable_item) =
  Location.msg ~loc:item_desc.Subst.Lazy.val_loc
    "%a is not representable.@ %a"
    Style.inline_code (Ident.name item)
    (Jkind.Violation.report_with_offender
       ~offender:(fun ppf -> type_expr ppf item_type)
       env)
    violation

let report_error ~loc env = function
    Cannot_apply mty ->
      Location.errorf ~loc
        "@[This module is not a functor; it has type@ %a@]"
        (Style.as_inline_code modtype) mty
  | Not_included errs ->
      Location.errorf ~loc ~footnote:Out_type.Ident_conflicts.err_msg
        "@[<v>Signature mismatch:@ %a@]"
        Includemod_errorprinter.err_msgs errs
  | Not_included_functor errs ->
      Location.errorf ~loc ~footnote:Out_type.Ident_conflicts.err_msg
        "@[<v>Signature mismatch in included functor's parameter:@ %a@]"
        Includemod_errorprinter.err_msgs errs
  | Cannot_eliminate_dependency (dep_type, mty) ->
      let hint =
        match dep_type with
        | Functor_applied -> "Please bind the argument to a module identifier"
        | Functor_included -> "This functor can't be included directly; please \
                               apply it to an explicit argument"
      in
      Location.errorf ~loc
        "@[This functor has type@ %a@ \
           The parameter cannot be eliminated in the result type.@ \
           %s.@]"
        (Style.as_inline_code modtype) mty
        hint
  | Signature_expected ->
      Location.errorf ~loc "This module type is not a signature"
  | Structure_expected mty ->
      Location.errorf ~loc
        "@[This module is not a structure; it has type@ %a"
        (Style.as_inline_code modtype) mty
  | Functor_expected mty ->
      Location.errorf ~loc
        "@[This module is not a functor; it has type@ %a"
        (Style.as_inline_code modtype) mty
  | Signature_parameter_expected mty ->
      Location.errorf ~loc
        "@[The type of this functor is:@ %a. @ Its parameter is not a signature."
        (Style.as_inline_code modtype) mty
  | Signature_result_expected mty ->
      Location.errorf ~loc
        "@[The type of this functor's result is not includable; it is@ %a"
        (Style.as_inline_code modtype) mty
  | Recursive_include_functor ->
      Location.errorf ~loc
        "@[Including a functor is not supported in recursive module signatures @]"
  | With_no_component lid ->
      Location.errorf ~loc
        "@[The signature constrained by %a has no component named %a@]"
        Style.inline_code "with"
        (Style.as_inline_code longident) lid
  | With_mismatch(lid, explanation) ->
      Location.errorf ~loc ~footnote:Out_type.Ident_conflicts.err_msg
        "@[<v>\
           @[In this %a constraint, the new definition of %a@ \
             does not match its original definition@ \
             in the constrained signature:@]@ \
         %a@]"
        Style.inline_code "with"
        (Style.as_inline_code longident) lid
        Includemod_errorprinter.err_msgs explanation
  | With_makes_applicative_functor_ill_typed(lid, path, explanation) ->
      Location.errorf ~loc ~footnote:Out_type.Ident_conflicts.err_msg
        "@[<v>\
           @[This %a constraint on %a makes the applicative functor @ \
             type %a ill-typed in the constrained signature:@]@ \
         %a@]"
        Style.inline_code "with"
        (Style.as_inline_code longident) lid
        Style.inline_code (Path.name path)
        Includemod_errorprinter.err_msgs explanation
  | With_makes_impure_functor_argument(lid, path, inner) ->
      Location.errorf ~loc
        "@[This %a constraint on %a makes the functor %a,@ which@ is@ not@ \
         pure,@ appear@ in@ the@ functor@ argument@ of@ %a@ in@ the@ \
         constrained@ signature@ (because -pure-functor-args is enabled).@]"
        Style.inline_code "with"
        (Style.as_inline_code longident) lid
        Style.inline_code (Path.name inner)
        Style.inline_code (Path.name path)
  | Modsubst_makes_impure_functor_argument(name, path, inner) ->
      Location.errorf ~loc
        "@[This substitution of %a makes the functor %a,@ which@ is@ not@ \
         pure,@ appear@ in@ the@ functor@ argument@ of@ %a@ in@ the@ \
         signature@ (because -pure-functor-args is enabled).@]"
        Style.inline_code name
        Style.inline_code (Path.name inner)
        Style.inline_code (Path.name path)
  | Impure_functor_applies_own_module (path, item) ->
      let pp_item ppf = function
        | None -> ()
        | Some item -> Format_doc.fprintf ppf "@ (in@ %a)" Style.inline_code item
      in
      Location.errorf ~loc
        "@[This functor is not pure,@ and@ its@ result@ mentions@ %a%a,@ \
         which@ applies@ a@ functor@ to@ one@ of@ the@ result's@ own@ \
         modules,@ in@ a@ way@ that@ cannot@ be@ removed@ from@ its@ type@ \
         (because -pure-functor-args is enabled).@ \
         Applying@ this@ functor@ in@ a@ path@ would@ make@ it@ appear@ in@ \
         the@ functor@ argument@ of@ that@ application.@]"
        Style.inline_code (Path.name path) pp_item item
  | With_changes_module_alias(lid, id, path) ->
      Location.errorf ~loc
        "@[<v>\
           @[This %a constraint on %a changes %a, which is aliased @ \
             in the constrained signature (as %a)@].@]"
        Style.inline_code "with"
        (Style.as_inline_code longident) lid
        Style.inline_code (Path.name path)
        Style.inline_code (Ident.name id)
  | With_cannot_remove_constrained_type ->
      Location.errorf ~loc
        "@[<v>Destructive substitutions are not supported for constrained @ \
              types (other than when replacing a type constructor with @ \
              a type constructor with the same arguments).@]"
  | With_cannot_remove_packed_modtype (p,mty) ->
      let[@manual.ref "ss:module-type-substitution"] manual_ref =
        [ 12; 7; 3 ]
      in
      let pp_constraint ppf (p,mty) =
        fprintf ppf "%s := %a" (Path.name p) modtype mty
      in
      Location.errorf ~loc
        "This %a constraint@ %a@ makes a packed module ill-formed.@ %a"
        Style.inline_code "with"
        (Style.as_inline_code pp_constraint) (p,mty)
        Misc.print_see_manual manual_ref
  | With_package_manifest (lid, ty) ->
      Location.errorf ~loc
        "In the constrained signature, type %a is defined to be %a.@ \
         Package %a constraints may only be used on abstract types."
        (Style.as_inline_code longident) lid
        (Style.as_inline_code type_expr) ty
        Style.inline_code "with"
  | Repeated_name(kind, name) ->
      Location.errorf ~loc
        "@[Multiple definition of the %s name %a.@ \
         Names must be unique in a given structure or signature.@]"
        (Sig_component_kind.to_string kind) Style.inline_code name
  | Non_generalizable { vars; expression } ->
      let[@manual.ref "ss:valuerestriction"] manual_ref = [ 6; 1; 2 ] in
      Out_type.prepare_for_printing vars;
      Out_type.add_type_to_preparation expression;
      Location.errorf ~loc
        "@[The type of this expression,@ %a,@ \
         contains the non-generalizable type variable(s): %a.@ %a@]"
        (Style.as_inline_code Out_type.prepared_type_scheme) expression
        (pp_print_list ~pp_sep:(fun f () -> fprintf f ",@ ")
           (Style.as_inline_code Out_type.prepared_type_scheme)) vars
        Misc.print_see_manual manual_ref
  | Non_generalizable_module { vars; mty; item } ->
      let[@manual.ref "ss:valuerestriction"] manual_ref = [ 6; 1; 2 ] in
      Out_type.prepare_for_printing vars;
      Out_type.add_type_to_preparation item.val_type;
      Location.errorf ~loc
        "@[The type of this module,@ %a,@ \
         contains non-generalizable type variable(s).@ %a@]"
        modtype mty
        Misc.print_see_manual manual_ref
        ~sub:[ Location.msg ~loc:item.val_loc
                 "The type of this value,@ %a,@ \
                  contains the non-generalizable type variable(s) %a."
                 (Style.as_inline_code Out_type.prepared_type_scheme)
                 item.val_type
                 (pp_print_list ~pp_sep:(fun f () -> fprintf f ",@ ")
                  @@ Style.as_inline_code Out_type.prepared_type_scheme) vars
             ]
  | Implementation_is_required intf_name ->
      Location.errorf ~loc
        "@[The interface %a@ declares values, not just types.@ \
           An implementation must be provided.@]"
        Location.Doc.quoted_filename intf_name
  | Interface_not_compiled intf_name ->
      Location.errorf ~loc
        "@[Could not find the .cmi file for interface@ %a.@]"
        Location.Doc.quoted_filename intf_name
  | Pack_interface_is_static intf_name ->
      Location.errorf ~loc
        "@[The interface %a@ starts with %a or %a,@ \
           which -pack does not support.@]"
        Location.Doc.quoted_filename intf_name
        Style.inline_code "@@ static"
        Style.inline_code "@@ dynamic"
  | Not_allowed_in_functor_body tj ->
      Location.errorf ~loc
        "@[This expression creates fresh %s.@ %s@]"
        (Mtype.Contains_type_or_jkind.to_string_plural tj)
        "It is not allowed inside applicative functors."
  | Not_includable_in_functor_body tj ->
      Location.errorf ~loc
        "@[This functor creates fresh %s when applied.@ %s@]"
        (Mtype.Contains_type_or_jkind.to_string_plural tj)
        "Including it is not allowed inside applicative functors."
  | Impure_in_pure_functor what ->
      Location.errorf ~loc
        "@[%s@ The body of a pure functor (marked %a) must not have side \
         effects.@]"
        what Style.inline_code "[@pure]"
  | Not_a_packed_module ty ->
      Location.errorf ~loc
        "This expression is not a packed module. It has type@ %a"
        (Style.as_inline_code type_expr) ty
  | Incomplete_packed_module ty ->
      Location.errorf ~loc
        "The type of this packed module contains variables:@ %a"
        (Style.as_inline_code type_expr) ty
  | Scoping_pack (lid, ty) ->
      Location.errorf ~loc
        "The type %a in this module cannot be exported.@ \
         Its type contains local dependencies:@ %a"
        (Style.as_inline_code longident) lid
        (Style.as_inline_code type_expr) ty
  | Recursive_module_require_explicit_type ->
      Location.errorf ~loc "Recursive modules require an explicit module type."
  | Apply_generative ->
      Location.errorf ~loc
        "This is a generative functor. It can only be applied to %a"
        Style.inline_code "()"
  | Cannot_scrape_alias p ->
      Location.errorf ~loc
        "This is an alias for module %a, which is missing"
        (Style.as_inline_code path) p
  | Cannot_alias p ->
      Location.errorf ~loc
        "Functor arguments, such as %a, cannot be aliased"
        (Style.as_inline_code path) p
  | Cannot_scrape_package_type p ->
      Location.errorf ~loc
        "The type of this packed module refers to %a, which is missing"
        (Style.as_inline_code path) p
  | Badly_formed_signature (context, err) ->
     let report = Typedecl.report_error ~loc err in
     let txt =
       Format_doc.doc_printf "In %s:@ %a"
         context
         Format_doc.pp_doc report.main.txt
     in
     { report with main = { report.main with txt} }
  | Cannot_hide_id Illegal_shadowing
      { shadowed_item_kind; shadowed_item_id; shadowed_item_loc;
        shadower_id; user_id; user_kind; user_loc } ->
      let shadowed =
        Printtyp.namespaced_ident shadowed_item_kind shadowed_item_id
      in
      let shadower =
        Printtyp.namespaced_ident shadowed_item_kind shadower_id
      in
      let shadowed_item_kind= Sig_component_kind.to_string shadowed_item_kind in
      let shadowed_msg =
        Location.msg ~loc:shadowed_item_loc
          "@[%s %a came from this include.@]"
          (String.capitalize_ascii shadowed_item_kind)
          Style.inline_code shadowed
      in
      let invalid_part = invalid_part_of_user_kind user_kind in
      let user_msg =
        Location.msg ~loc:user_loc
        "@[The %s %a has no valid %s@ if %a is shadowed.@]"
        (Sig_component_kind.to_string user_kind)
         Style.inline_code (Ident.name user_id)
         invalid_part
         Style.inline_code shadowed
      in
      Location.errorf ~loc ~sub:[shadowed_msg; user_msg]
        "Illegal shadowing of included %s %a@ by %a."
        shadowed_item_kind
        Style.inline_code shadowed
        Style.inline_code shadower
  | Cannot_hide_id Appears_in_signature
      { opened_item_kind; opened_item_id; user_id; user_kind; user_loc } ->
      let opened_item_kind= Sig_component_kind.to_string opened_item_kind in
      let opened_id = Ident.name opened_item_id in
      let invalid_part = invalid_part_of_user_kind user_kind in
      let user_msg =
        Location.msg ~loc:user_loc
          "@[The %s %a has no valid %s@ if %a is hidden.@]"
          (Sig_component_kind.to_string user_kind)
          Style.inline_code (Ident.name user_id)
          invalid_part
          Style.inline_code opened_id
      in
      Location.errorf ~loc ~sub:[user_msg]
        "The %s %a introduced by this open appears in the signature."
        opened_item_kind
        Style.inline_code opened_id
  | Invalid_type_subst_rhs ->
      Location.errorf ~loc "Only type synonyms are allowed on the right of %a"
        Style.inline_code  ":="
  | Non_packable_local_modtype_subst p ->
      let[@manual.ref "ss:module-type-substitution"] manual_ref =
        [ 12; 7; 3 ]
      in
      Location.errorf ~loc
        "The module type@ %a@ is not a valid type for a packed module:@ \
         it is defined as a local substitution (temporary name)@ \
         for an anonymous module type.@ %a"
        Style.inline_code (Path.name p)
        Misc.print_see_manual manual_ref
 | Strengthening_mismatch(lid, explanation) ->
      let main ppf = Includemod_errorprinter.err_msgs ppf explanation in
      Location.errorf ~loc
        "@[<v>\
           @[In this strengthened module type, the type of %a@ \
             does not match the underlying type@]@ \
           %t@]"
        (Style.as_inline_code longident) lid
        main
  | Cannot_pack_parameter ->
      Location.errorf ~loc
        "Cannot compile a parameter with -for-pack."
  | Compiling_as_parameterised_parameter ->
      Location.errorf ~loc
        "@[Cannot combine -as-parameter with -parameter: parameters cannot@ \
         be parameterised.@]"
  | Cannot_compile_implementation_as_parameter ->
      Location.errorf ~loc
        "Cannot compile an implementation with -as-parameter."
  | Cannot_implement_parameter(modname, _filename) ->
      Location.errorf ~loc
        "@[The interface for %a@ was compiled with -as-parameter.@ \
         It cannot be implemented directly.@]"
        Compilation_unit.Name.print_as_inline_code modname
  | Argument_for_non_parameter(param, path) ->
      Location.errorf ~loc
        "Interface %a@ found for module@ %a@ is not flagged as a parameter.@ \
         It cannot be the parameter type for this argument module."
        Style.inline_code path
        (Style.as_inline_code Global_module.Name.print) param
  | Inconsistent_argument_types
        { new_arg_type; old_source_file; old_arg_type } ->
      let pp_arg_type ppf arg_type =
        match arg_type with
        | None -> Format_doc.fprintf ppf "without -as-argument-for"
        | Some arg_type ->
            Format_doc.fprintf ppf "with -as-argument-for %a"
              Global_module.Parameter_name.print arg_type
      in
      Location.errorf ~loc
        "Inconsistent usage of -as-argument-for. Interface@ %s@ was compiled \
         %a@ but this module is being compiled@ %a."
        old_source_file
        pp_arg_type old_arg_type
        pp_arg_type new_arg_type
  | Cannot_find_argument_type arg_type ->
      Location.errorf ~loc
        "Parameter module %a@ specified by -as-argument-for cannot be found."
        (Style.as_inline_code Global_module.Parameter_name.print) arg_type
  | Duplicate_parameter_name name ->
      Location.errorf ~loc
        "This instance has multiple arguments with the name %a."
        (Style.as_inline_code Global_module.Parameter_name.print) name
  | Laws_not_supported ->
      Location.errorf ~loc "Laws are not supported yet."
  | Unrepresentable_include unrep ->
      Location.errorf ~loc ~sub:[unrepresentable_item_msg env unrep]
        "This module contains unrepresentable items, so it cannot be included."
  | Unrepresentable_open unrep ->
      Location.errorf ~loc ~sub:[unrepresentable_item_msg env unrep]
        "This module contains unrepresentable items, so it cannot be opened."
  | Unrepresentable_argument (param, unrep) ->
      Location.errorf ~loc ~sub:[unrepresentable_item_msg env unrep]
        "This module contains unrepresentable items, so it cannot be used as \
         an@ argument for parameter %a."
        (Style.as_inline_code Global_module.Parameter_name.print) param

let report_error env ~loc err =
  Printtyp.wrap_printing_env ~error:true env
    (fun () -> report_error env ~loc err)

let report_errors ~loc errors =
  let errors = Typing_recovery.Error_set.to_list errors in
  Location.multiple_errors ~loc errors

let () =
  Location.register_error_of_exn
    (function
      | Error.In_context (loc, env, err) ->
          Some (report_error ~loc env err)
      | Error_forward err ->
          Some err
      | Errors (loc, errors) ->
          Some (report_errors ~loc errors)
      | _ ->   None
    )

let reset ~preserve_persistent_env =
  Env.reset_cache ~preserve_persistent_env;
  Envaux.reset_cache ~preserve_persistent_env;
  Typetexp.TyVarEnv.reset ()
