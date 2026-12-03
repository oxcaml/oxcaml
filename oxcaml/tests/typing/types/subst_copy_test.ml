(* Ported from Leo White (AI)'s later unit tests, for code that no other test
   reaches. *)

(* The copies of types that [Subst.type_expr] makes: which parts of them are
   shared with the original, and which are substituted.

   The copy of a variant whose row variable is generalized is independent of the
   original. The copy of one whose row variable isn't generalized shares that
   row variable and the undetermined fields of the row with the original, so
   that instantiating the original instantiates the copy, unless the row is
   static or private (its row variable is then a type constructor), or the
   substitution duplicates variables (it then makes persistent copies). A
   universal row variable is shared. *)

open Types
open Types_test_util

let value = Jkind.Builtin.value ~why:(Unknown "subst_copy_test")

(* A variant [[< `A | `B > `A ]] whose row variable is [more]; with [`B] present
   if [static]. *)
let variant ~level ~more ~static =
  let fields =
    [ "A", rf_present None;
      ( "B",
        if static
        then rf_present None
        else rf_either [] ~no_arg:true ~matched:false ) ]
  in
  Btype.newty2 ~level
    (Tvariant (create_row ~fields ~more ~closed:true ~fixed:None ~name:None))

let row ty = match get_desc ty with Tvariant row -> row | _ -> assert false

let field_b ty = List.assoc "B" (row_fields (row ty))

let check name ?(s = Subst.identity) ty =
  let copy = Subst.type_expr s ty in
  let shares_more = eq_type (row_more (row copy)) (row_more (row ty)) in
  let b_before = row_field_repr (field_b copy) in
  (match row_field_repr (field_b ty) with
  | Reither _ -> link_row_field_ext ~inside:(field_b ty) rf_absent
  | _ -> ());
  let b_after = row_field_repr (field_b copy) in
  let fields = List.length (row_fields (row copy)) in
  let persistent = get_id (row_more (row copy)) < 0 in
  let show = function
    | Rpresent _ -> "present"
    | Reither _ -> "undetermined"
    | Rabsent -> "absent"
  in
  Printf.printf "%s: %d fields, row variable shared %b%s, `B %s, then %s\n" name
    fields shares_more
    (if persistent then " (persistent copy)" else "")
    (show b_before) (show b_after)

let () =
  section "copies";
  let var ~level = Btype.newty2 ~level (Tvar { name = None; jkind = value }) in
  let generic = Btype.generic_level in
  check "generalized"
    (variant ~level:generic ~more:(var ~level:generic) ~static:false);
  check "not generalized" (variant ~level:1 ~more:(var ~level:1) ~static:false);
  check "generalized, row variable not"
    (variant ~level:generic ~more:(var ~level:1) ~static:false);
  check "generalized, universal row variable"
    (variant ~level:generic
       ~more:
         (Btype.newty2 ~level:generic (Tunivar { name = None; jkind = value }))
       ~static:false);
  check "not generalized, static"
    (variant ~level:1 ~more:(var ~level:1) ~static:true);
  let private_row =
    Btype.newty2 ~level:1
      (Tconstr (Path.Pident (Ident.create_local "t#row"), [], ref Mnil))
  in
  check "not generalized, private"
    (variant ~level:1 ~more:private_row ~static:false);
  check "not generalized, duplicating variables"
    ~s:(Subst.with_additional_action Duplicate_variables Subst.identity)
    (variant ~level:1 ~more:(var ~level:1) ~static:false)

let () =
  section "variants sharing their row variable";
  (* Two variant types with the same row variable have the same copy, whose row
     variable is the copy of the row variable. *)
  let generic = Btype.generic_level in
  let more =
    Btype.newty2 ~level:generic (Tvar { name = None; jkind = value })
  in
  let v1 = variant ~level:generic ~more ~static:false
  and v2 = variant ~level:generic ~more ~static:false in
  let tuple =
    Btype.newgenty (Ttuple [None, v1; None, v2; None, v2; None, more])
  in
  match get_desc (Subst.type_expr Subst.identity tuple) with
  | Ttuple [(_, c1); (_, c2); (_, c3); (_, cm)] ->
    Printf.printf "same copy: %b, %b\n" (eq_type c1 c2) (eq_type c1 c3);
    Printf.printf "row variable: the copy's %b, the original's %b\n"
      (eq_type cm (row_more (row c1)))
      (eq_type cm more)
  | _ -> assert false

let () =
  section "row variables copied first";
  (* When variables are duplicated, a row variable met before its variant is
     copied once: the copy of the variant has that copy as row variable. *)
  let generic = Btype.generic_level in
  let more =
    Btype.newty2 ~level:generic (Tvar { name = None; jkind = value })
  in
  let v = variant ~level:generic ~more ~static:false in
  let tuple = Btype.newgenty (Ttuple [None, more; None, v]) in
  let dup = Subst.with_additional_action Duplicate_variables Subst.identity in
  match get_desc (Subst.type_expr dup tuple) with
  | Ttuple [(_, cm); (_, cv)] ->
    Printf.printf
      "row variable: the copy's %b, the original's %b, persistent %b\n"
      (eq_type (row_more (row cv)) cm)
      (eq_type cm more)
      (get_id cm < 0)
  | _ -> assert false

let () =
  section "arrows";
  (* The copy of an arrow copies its argument and result, with their modes, and
     has its own commutation flag. *)
  let ty =
    match fst (typecheck "let f (x : int @ local) = \"s\"") with
    | [Sig_value (_, vd, _)] -> vd.val_type
    | _ -> assert false
  in
  let copy = Subst.type_expr Subst.identity ty in
  Printf.printf "copy: %s\n" (Format.asprintf "%a" Printtyp.type_expr copy);
  (match get_desc ty, get_desc copy with
  | Tarrow (_, arg, ret, _), Tarrow (_, arg', ret', _) ->
    Printf.printf "argument shared %b, result shared %b\n" (eq_type arg arg')
      (eq_type ret ret')
  | _ -> assert false);
  let arrow =
    match get_desc ty with
    | Tarrow (a, arg, ret, _) ->
      Btype.newgenty (Tarrow (a, arg, ret, commu_var ()))
    | _ -> assert false
  in
  match get_desc arrow, get_desc (Subst.type_expr Subst.identity arrow) with
  | Tarrow (_, _, _, c), Tarrow (_, _, _, c') ->
    set_commu_ok c';
    Printf.printf "commutation flag of the original kept: %b\n"
      (not (is_commu_ok c))
  | _ -> assert false

let () =
  section "other types";
  (* The copy of a type with mod bounds copies the type; the copy of the type of
     a kind substitutes the kind. *)
  let int_copy = Btype.newgenty (Ttuple [None, Predef.type_int]) in
  let ty = Btype.newgenty (Tmod (int_copy, Btype.Jkind0.Mod_bounds.max)) in
  (match get_desc (Subst.type_expr Subst.identity ty) with
  | Tmod (ty', _) ->
    Printf.printf "mod bounds: type shared %b, %s\n" (eq_type ty' int_copy)
      (Format.asprintf "%a" Printtyp.type_expr ty')
  | _ -> assert false);
  let k = Ident.create_local "k" and k' = Ident.create_local "k'" in
  let jkind =
    Btype.Jkind0.of_const ~annotation:None ~why:Imported ~quality:Not_best
      ~ran_out_of_fuel_during_normalize:false
      (Btype.Jkind0.Const.of_path (Pident k))
  in
  let ty = Btype.newgenty (Tof_kind jkind) in
  match
    get_desc (Subst.type_expr (Subst.add_jkind k (Pident k') Subst.identity) ty)
  with
  | Tof_kind jkind ->
    Printf.printf "type of a kind: %s\n"
      (match jkind.jkind.base with
      | Kconstr (p, _, _) -> Path.name p
      | Layout _ -> "layout")
  | _ -> assert false

(* Substituting a type [t] by a type [u]. *)
let t = Ident.create_local "t"

and u = Ident.create_local "u"

let t_by_u = Subst.add_type t (Path.Pident u) Subst.identity

let tconstr p args = Btype.newgenty (Tconstr (p, args, ref Mnil))

(* The names of the type constructors in [ty], and the names of its object types
   (after [#]) and variant types (in brackets). *)
let constructors ty =
  let names = ref [] in
  let rec visit ty =
    (match get_desc ty with
    | Tconstr (p, _, _) -> names := Path.name p :: !names
    | Tobject (_, { contents = Some (p, _) }) ->
      names := ("#" ^ Path.name p) :: !names
    | Tvariant row -> (
      match row_name row with
      | Some (p, _) -> names := ("[" ^ Path.name p ^ "]") :: !names
      | None -> ())
    | _ -> ());
    Btype.iter_type_expr visit (Fun.const ()) ty
  in
  visit ty;
  String.concat " " (List.rev !names)

let () =
  section "paths in types";
  (* Every path to [t] becomes a path to [u]: in package constraints, in the
     names of object and variant types and in their arguments. *)
  let t_ty = tconstr (Path.Pident t) [] in
  let pack =
    Btype.newgenty
      (Tpackage
         { pack_path = Pident (Ident.create_local "S");
           pack_cstrs = [["x"], t_ty]
         })
  in
  let obj =
    Btype.newgenty
      (Tobject (Btype.newgenty Tnil, ref (Some (Path.Pident t, [t_ty]))))
  in
  let var =
    Btype.newgenty
      (Tvariant
         (create_row
            ~fields:["A", rf_present None]
            ~more:(Btype.newgenty Tnil) ~closed:true ~fixed:None
            ~name:(Some (Path.Pident t, [t_ty]))))
  in
  List.iter
    (fun (name, ty) ->
      Printf.printf "%s: %s\n" name (constructors (Subst.type_expr t_by_u ty)))
    ["package", pack; "object", obj; "variant", var]

let () =
  section "universal variables";
  (* The kind of a universal variable is substituted too, also in the copy made
     when duplicating variables. *)
  let k = Ident.create_local "k" and k' = Ident.create_local "k'" in
  let jkind =
    Btype.Jkind0.of_const ~annotation:None ~why:Imported ~quality:Not_best
      ~ran_out_of_fuel_during_normalize:false
      (Btype.Jkind0.Const.of_path (Path.Pident k))
  in
  let univar = Btype.newgenty (Tunivar { name = Some "a"; jkind }) in
  let k_by_k' = Subst.add_jkind k (Path.Pident k') Subst.identity in
  List.iter
    (fun (name, s) ->
      match get_desc (Subst.type_expr s univar) with
      | Tunivar { jkind; _ } ->
        Printf.printf "%s: %s\n" name
          (match jkind.jkind.base with
          | Kconstr (p, _, _) -> Path.name p
          | Layout _ -> "layout")
      | _ -> print_endline "not a universal variable")
    [ "kind", k_by_k';
      ( "kind, duplicating variables",
        Subst.with_additional_action Duplicate_variables k_by_k' ) ]

let () =
  section "self types";
  (* The type of self, before it is generalized, isn't copied (it is that of the
     class being defined), unless variables are duplicated. *)
  let self level =
    Btype.newty2 ~level
      (Tfield
         ( Btype.dummy_method,
           field_public,
           Btype.newgenty Tnil,
           Btype.newgenty Tnil ))
  in
  let dup = Subst.with_additional_action Duplicate_variables Subst.identity in
  List.iter
    (fun (name, s, ty) ->
      Printf.printf "%s: %s\n" name
        (if eq_type ty (Subst.type_expr s ty) then "kept" else "copied"))
    [ "not generalized", Subst.identity, self 1;
      "generalized", Subst.identity, self Btype.generic_level;
      "not generalized, duplicating variables", dup, self 1 ]

let () =
  section "variables whose kind is unchanged";
  (* A variable whose kind the substitution doesn't change is kept, whatever the
     shape of its layout. *)
  let open Jkind_types in
  let axes = Scannable_axes.max in
  let scannable = Sort.of_const Sort.Const.scannable in
  let var base =
    let value : jkind_lr =
      Jkind.Builtin.value ~why:(Unknown "subst_copy_test")
    in
    let jkind : jkind_lr =
      { value with jkind = { value.jkind with base = Layout base } }
    in
    Btype.newgenty (Tvar { name = None; jkind })
  in
  List.iter
    (fun (name, base) ->
      let v = var base in
      Printf.printf "%s: %s\n" name
        (if eq_type v (Subst.type_expr Subst.identity v)
         then "kept"
         else "copied"))
    [ ( "addressable sort",
        Layout.Sort (Sort.of_desc (Sort.Addressable scannable), axes) );
      ( "product sort",
        Layout.Sort (Sort.of_desc (Sort.Product [scannable; scannable]), axes) );
      "addressable layout", Layout.Addressable (Layout.Sort (scannable, axes));
      "boxed layout", Layout.Box (Layout.Sort (scannable, axes), axes);
      ( "product layout",
        Layout.Product
          [Layout.Sort (scannable, axes); Layout.Sort (scannable, axes)] ) ]

let () =
  section "with-bounds of the kinds of types";
  (* The types in the with-bounds of the kind of a declaration are
     substituted. *)
  let sg, _ = typecheck "type u type r : immutable_data with u" in
  let u =
    match sg with Sig_type (id, _, _, _) :: _ -> id | _ -> assert false
  in
  let w = Ident.create_local "w" in
  let r = match sg with [_; r] -> r | _ -> assert false in
  match
    Subst.signature Keep (Subst.add_type u (Path.Pident w) Subst.identity) [r]
  with
  | [Sig_type (_, decl, _, _)] ->
    Format.printf "with-bounds of the kind of r, with u replaced by w: %a@."
      (Format_doc.compat Jkind.With_bounds.format)
      decl.type_jkind.jkind.with_bounds
  | _ -> assert false
