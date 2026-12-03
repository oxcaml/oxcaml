(* Substitutions on paths, declarations and types through [Subst]'s interface,
   including the inputs that the compiler never passes. *)

open Types
open Types_test_util

let ident = Ident.create_local

let m = ident "M"

let n = ident "N"

let path_to_string p = Path.name p

let () =
  section "paths";
  let s = Subst.add_module m (Pident n) Subst.identity in
  (* The type of the inline record of an extension constructor [M.A] is in the
     module of the constructor. *)
  let ext p = Path.Pextra_ty (p, Pext_ty) in
  Printf.printf "M.A extension record: %s\n"
    (path_to_string (Subst.type_path s (ext (Pdot (Pident m, "A")))));
  Printf.printf "A extension record: %s\n"
    (path_to_string (Subst.type_path s (ext (Pident (ident "A")))));
  (* [unsafe] makes a substitution usable where unsafe ones are. *)
  let t = ident "t" in
  let s' = Subst.add_type t (Pident n) Subst.identity in
  Printf.printf "unsafe: %b\n"
    (Result.is_ok (Subst.Unsafe.compose (Subst.unsafe s') Subst.identity))

let () =
  section "ill-formed paths";
  let app = Path.Papply (Pident m, Pident n) in
  let ext = Path.Pextra_ty (Pident (ident "t"), Punboxed_ty) in
  let s = Subst.identity in
  Printf.printf "module_path of a type path: %s\n"
    (outcome (fun () -> Subst.module_path s ext));
  Printf.printf "modtype_path of an application: %s\n"
    (outcome (fun () -> Subst.modtype_path s app));
  Printf.printf "modtype_path of a type path: %s\n"
    (outcome (fun () -> Subst.modtype_path s ext));
  Printf.printf "type_path of an application: %s\n"
    (outcome (fun () -> Subst.type_path s app));
  Printf.printf "type_path of the extension record of an application: %s\n"
    (outcome (fun () -> Subst.type_path s (Pextra_ty (app, Pext_ty))));
  Printf.printf "modtype of an application: %s\n"
    (outcome (fun () -> Subst.modtype Keep s (Mty_ident app)))

let () =
  section "declarations";
  (* [module_declaration] and [modtype_declaration] substitute the paths in the
     module types they declare. *)
  let s = Subst.add_module m (Pident n) Subst.identity in
  let mty = Mty_ident (Pdot (Pident m, "S")) in
  let show = function Mty_ident p -> path_to_string p | _ -> "other" in
  let md =
    { md_type = mty;
      md_modalities = Mode.Modality.undefined;
      md_attributes = [];
      md_loc = Location.none;
      md_uid = Uid.internal_not_actually_unique
    }
  in
  let mtd =
    { mtd_type = Some mty;
      mtd_attributes = [];
      mtd_loc = Location.none;
      mtd_uid = Uid.internal_not_actually_unique
    }
  in
  Printf.printf "module declaration: %s\n"
    (show (Subst.module_declaration Keep s md).md_type);
  Printf.printf "module type declaration: %s\n"
    (match (Subst.modtype_declaration Keep s mtd).mtd_type with
    | Some mty -> show mty
    | None -> "abstract");
  (* A composition gives declarations the location of the last of its
     substitutions that has one. *)
  let loc =
    { Location.none with loc_start = { Lexing.dummy_pos with pos_lnum = 7 } }
  in
  let line s = (Subst.module_declaration Keep s md).md_loc.loc_start.pos_lnum in
  let s' =
    Subst.change_locs (Subst.add_module n (Pident m) Subst.identity) loc
  in
  Printf.printf "line after composing: %d, in the other order: %d\n"
    (line (Subst.compose s s'))
    (line (Subst.compose s' s));
  (* Composing with the identity changes nothing. *)
  Printf.printf "identity, then M by N: %s\n"
    (show
       (Subst.module_declaration Keep (Subst.compose Subst.identity s) md)
         .md_type)

let var () = Btype.newgenvar (Jkind.Builtin.value ~why:Boxed)

let duplicate = Subst.with_additional_action Duplicate_variables Subst.identity

let saving () = Subst.with_additional_action Prepare_for_saving Subst.identity

let () =
  section "composition of additional actions";
  let v = var () in
  let duplicates s = Subst.type_expr s v != v in
  Printf.printf "identity duplicates: %b\n" (duplicates Subst.identity);
  Printf.printf "duplicating twice duplicates: %b\n"
    (duplicates (Subst.compose duplicate duplicate));
  (* Preparing for saving reports layouts that are still variables. *)
  let sort_var = Btype.newgenvar (Jkind.of_new_sort ~why:Match ~level:1) in
  let saves s =
    match Subst.type_expr s sort_var with
    | _ -> "saved"
    | exception exn -> (
      match Location.error_of_exn exn with
      | Some (`Ok err) ->
        String.trim (Format.asprintf "%a" Location.print_report err)
      | _ -> raise exn)
  in
  Printf.printf "saving: %s\n" (saves (saving ()));
  Printf.printf "duplicating, then saving: %s\n"
    (saves (Subst.compose duplicate (saving ())));
  Printf.printf "saving, then duplicating: %s\n"
    (saves (Subst.compose (saving ()) duplicate));
  (* Loading and saving use the sort variables of different compilation units,
     which can't be mixed. *)
  let loading = Subst.for_loading_cmi in
  Printf.printf "loading twice: %s\n"
    (outcome (fun () -> Subst.compose (loading ()) (loading ())));
  Printf.printf "saving twice: %s\n"
    (outcome (fun () -> Subst.compose (saving ()) (saving ())));
  Printf.printf "saving, then loading: %s\n"
    (outcome (fun () -> Subst.compose (saving ()) (loading ())))

let () =
  section "composition of kind substitutions";
  let sg, env = typecheck "kind_ k = value" in
  let k = match sg with [Sig_jkind (id, _, _)] -> id | _ -> assert false in
  let value = Option.get (Env.find_jkind (Pident k) env).jkind_manifest in
  let j = ident "j" and i = ident "i" in
  let s1 = Subst.Unsafe.add_jkind_path (Pident i) (Pident j) Subst.identity in
  let s2 = Subst.Unsafe.add_jkind (Pident j) value Subst.identity in
  (* CR-someday: composing a substitution of [i] by [j] with one of [j] by a
     constant kind should substitute [i] by that kind, but fails. The compiler
     doesn't compose kind substitutions. *)
  Printf.printf "i by j, then j by value: %s\n"
    (outcome (fun () -> Subst.Unsafe.compose s1 s2));
  (* The other way round, the kind of [j] has no [i] to substitute. *)
  Printf.printf "j by value, then i by j: %s\n"
    (outcome (fun () -> Subst.Unsafe.compose s2 s1))

let () =
  section "substitution of kinds in kind declarations";
  (* Substituting [k] by [value] in the declaration of a kind [k2] defined as
     [k] defines it as [value]. *)
  let sg, _ = typecheck "kind_ k kind_ k2 = k" in
  let k, sg =
    match sg with Sig_jkind (id, _, _) :: rest -> id, rest | _ -> assert false
  in
  let sg_value, env = typecheck "kind_ v = value" in
  let v =
    match sg_value with [Sig_jkind (id, _, _)] -> id | _ -> assert false
  in
  let value = Option.get (Env.find_jkind (Pident v) env).jkind_manifest in
  let s = Subst.Unsafe.add_jkind (Pident k) value Subst.identity in
  match Subst.Unsafe.signature Keep s sg with
  | Ok sg -> Format.printf "%a@." Printtyp.signature sg
  | Error _ -> print_endline "error"

let () =
  section "sort variables";
  let open Jkind_types in
  let ax = Scannable_axes.max in
  (* A variable whose layout is [layout]. *)
  let var layout =
    let jk : jkind_lr = Jkind.Builtin.value ~why:Boxed in
    Btype.newgenvar { jk with jkind = { jk.jkind with base = Layout layout } }
  in
  let rec sort_vars (sort : Sort.t) =
    match Sort.get_desc sort with
    | Var v -> [v]
    | Base _ | Univar _ -> []
    | Product sorts -> List.concat_map sort_vars sorts
    | Addressable sort -> sort_vars sort
  in
  let rec layout_vars : Sort.t Layout.t -> _ = function
    | Sort (sort, _) -> sort_vars sort
    | Product layouts -> List.concat_map layout_vars layouts
    | Any _ -> []
    | Addressable layout | Box (layout, _) -> layout_vars layout
  in
  let vars ty =
    match get_desc ty with
    | Tvar { jkind = { jkind = { base = Layout l; _ }; _ }; _ } -> layout_vars l
    | _ -> assert false
  in
  (* Loading an interface replaces the sort variables saved in it, wherever they
     are in layouts, by fresh ones. *)
  let loaded name layout =
    let ty = var layout in
    let ty' = Subst.type_expr (Subst.for_loading_cmi ()) ty in
    Printf.printf "%s: %d variables, all fresh: %b\n" name
      (List.length (vars ty'))
      (List.for_all (fun v -> not (Sort.Var.is_cmi_var v)) (vars ty'))
  in
  let v () = Sort.of_desc (Sort.Var (Sort.new_genvar_for_cmi ())) in
  loaded "product sort" (Sort (Sort.of_desc (Product [v (); v ()]), ax));
  loaded "addressable sort" (Sort (Sort.of_desc (Addressable (v ())), ax));
  loaded "product layout" (Product [Sort (v (), ax); Sort (v (), ax)]);
  loaded "boxed layout" (Box (Sort (v (), ax), ax));
  loaded "addressable sort without variables"
    (Sort (Sort.of_desc (Addressable (Sort.of_desc (Base Float64))), ax));
  (* The layout variables of values are generalised before saving. *)
  let sg, _ = typecheck "let x = 1" in
  let vd = match sg with [Sig_value (_, vd, _)] -> vd | _ -> assert false in
  let vd =
    { vd with
      val_lpoly = Lpoly.determined [Sort.proto_new_var ~level:1];
      val_modalities =
        Mode.Modality.of_const (Mode.Modality.zap_to_id vd.val_modalities)
    }
  in
  Printf.printf "saving a non-generic layout variable: %s\n"
    (outcome (fun () -> Subst.value_description (saving ()) vd))

let () =
  section "names of object types";
  (* An object type named by a type that is replaced by a type function loses
     its name, which no longer abbreviates it. *)
  let _, env = typecheck "type t = int" in
  let decl = find_type env "t" in
  let c = ident "c" in
  let obj =
    Btype.newgenty
      (Tobject (Btype.newgenty Tnil, ref (Some (Path.Pident c, []))))
  in
  let s =
    Subst.Unsafe.add_type_function (Pident c) ~params:[] ~body:Predef.type_int
      Subst.identity
  in
  match
    Subst.Unsafe.type_declaration s { decl with type_manifest = Some obj }
  with
  | Ok { type_manifest = Some ty; _ } ->
    Printf.printf "named: %b\n"
      (match get_desc ty with
      | Tobject (_, { contents = Some _ }) -> true
      | _ -> false)
  | _ -> print_endline "error"
