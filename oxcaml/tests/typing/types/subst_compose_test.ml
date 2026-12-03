(* Ported from Leo White (AI)'s tests that kill the mutants of typing/, with the
   replacement of [t#] by a type function reporting [Subst.Not_path], which
   escapes [outcome] in main. *)

(* Substitutions built with [Subst]'s interface, unsafe ones included. Applying
   [compose s1 s2] is applying [s1], then [s2], to every kind of path, to
   locations and to the other actions of the substitutions, and a memoized
   composition is only reused for the same pair of substitutions. Type
   functions, kinds replaced by paths or constant kinds, and the with-bounds of
   declarations allowed any mode crossing are substituted too. *)

open Types
open Types_test_util

let ident = Ident.create_local

let t = ident "t"

and u = ident "u"

and v = ident "v"

and w = ident "w"

let m = ident "M"

and n = ident "N"

and o = ident "O"

let s_ = ident "S"

and s1_ = ident "S1"

and s2_ = ident "S2"

let k = ident "k"

and k1 = ident "k1"

and k2 = ident "k2"

let name p = Path.name p

let loc file =
  let pos =
    { Lexing.pos_fname = file; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  { Location.loc_start = pos; loc_end = pos; loc_ghost = false }

let jkind_decl p =
  { jkind_loc = Location.none;
    jkind_uid = Shape.Uid.internal_not_actually_unique;
    jkind_manifest =
      Some
        { base = Kconstr (p, Jkind_types.Scannable_axes.max, Id);
          mod_bounds = Btype.Jkind0.Mod_bounds.max;
          with_bounds = No_with_bounds
        };
    jkind_attributes = []
  }

let jkind_name s p =
  match (Subst.jkind_declaration s (jkind_decl p)).jkind_manifest with
  | Some { base = Kconstr (p, _, _); _ } -> name p
  | _ -> "?"

(* What [s] does to the paths [t], [u], [M.x], [N.x], [S], [S1], [k], [k1]. *)
let show label s =
  Printf.printf
    "%s: t -> %s, u -> %s, M.x -> %s, N.x -> %s, S -> %s, S1 -> %s, k -> %s, \
     k1 -> %s\n"
    label
    (name (Subst.type_path s (Pident t)))
    (name (Subst.type_path s (Pident u)))
    (name (Subst.type_path s (Pdot (Pident m, "x"))))
    (name (Subst.type_path s (Pdot (Pident n, "x"))))
    (name (Subst.modtype_path s (Pident s_)))
    (name (Subst.modtype_path s (Pident s1_)))
    (jkind_name s (Pident k)) (jkind_name s (Pident k1))

let s1 =
  Subst.identity
  |> Subst.add_type t (Pident u)
  |> Subst.add_module m (Pident n)
  |> Subst.add_modtype s_ (Pident s1_)
  |> Subst.add_jkind k (Pident k1)

let s2 =
  Subst.identity
  |> Subst.add_type u (Pident v)
  |> Subst.add_module n (Pident o)
  |> Subst.add_modtype s1_ (Pident s2_)
  |> Subst.add_jkind k1 (Pident k2)

let () =
  section "paths";
  show "s1" s1;
  show "s2" s2;
  show "compose s1 s2" (Subst.compose s1 s2);
  show "compose s2 s1" (Subst.compose s2 s1);
  show "compose s1 identity" (Subst.compose s1 Subst.identity);
  show "compose identity s2" (Subst.compose Subst.identity s2);
  (* Memoized: the same composition again, then another one with [s2]. *)
  show "compose s1 s2 again" (Subst.compose s1 s2);
  let s1' = Subst.add_type t (Pident w) Subst.identity in
  show "compose s1' s2" (Subst.compose s1' s2);
  show "compose s1 s2 after" (Subst.compose s1 s2);
  (* The memoized composition is the same substitution, and composing with the
     identity gives the other substitution itself. *)
  let c = Subst.compose s1 s2 in
  Printf.printf "compose s1 s2, twice: the same %b\n" (Subst.compose s1 s2 == c);
  Printf.printf "compose s1 identity: s1 %b, compose identity s2: s2 %b\n"
    (Subst.compose s1 Subst.identity == s1)
    (Subst.compose Subst.identity s2 == s2);
  (* Substitutions composed with themselves, with compositions, and in both
     orders. [c] substitutes [t] by [u], and [u] by [w]: applying it twice
     substitutes [t] by [w]. *)
  let c =
    Subst.identity |> Subst.add_type t (Pident u) |> Subst.add_type u (Pident w)
  in
  let d = Subst.add_module m (Pident n) Subst.identity in
  let cd = Subst.compose c d in
  show "c" c;
  show "compose c d" cd;
  show "compose c (compose c d)" (Subst.compose c cd);
  show "compose d c" (Subst.compose d c);
  show "compose c c" (Subst.compose c c);
  show "compose d d" (Subst.compose d d)

let () =
  section "locations";
  let vd =
    match fst (typecheck "let x = 1") with
    | [Sig_value (_, vd, _)] -> vd
    | _ -> assert false
  in
  let file s = (Subst.value_description s vd).val_loc.loc_start.pos_fname in
  let l1 = Subst.change_locs s1 (loc "one.ml")
  and l2 = Subst.change_locs s2 (loc "two.ml") in
  Printf.printf "both moved: %s\n" (file (Subst.compose l1 l2));
  Printf.printf "first moved: %s\n" (file (Subst.compose l1 s2));
  Printf.printf "second moved: %s\n" (file (Subst.compose s1 l2));
  (* Duplicating variables drops locations under [-no-keep-locs]. *)
  let keep = !Clflags.keep_locs in
  Clflags.keep_locs := false;
  Fun.protect ~finally:(fun () -> Clflags.keep_locs := keep) @@ fun () ->
  let dup = Subst.with_additional_action Duplicate_variables s1 in
  Printf.printf "duplicating, then not: %s\n" (file (Subst.compose dup s2));
  Printf.printf "not, then duplicating: %s\n"
    (file
       (Subst.compose s2 (Subst.with_additional_action Duplicate_variables s1)))

let () =
  section "loading and saving";
  (* Substitutions that load from and save to .cmi files can't be composed. *)
  let saving = Subst.with_additional_action Prepare_for_saving s1 in
  let loading = Subst.add_type u (Pident v) (Subst.for_loading_cmi ()) in
  Printf.printf "saving then loading: %s\n"
    (outcome (fun () -> Subst.compose saving loading));
  Printf.printf "loading then saving: %s\n"
    (outcome (fun () -> Subst.compose loading saving))

let manifest_to_string (decl : type_declaration) =
  match decl.type_manifest with
  | Some ty -> Format.asprintf "%a" Printtyp.type_expr ty
  | None -> "abstract"

let decl_with_manifest ty =
  let decl =
    match fst (typecheck "type x") with
    | [Sig_type (_, decl, _, _)] -> decl
    | _ -> assert false
  in
  { decl with type_manifest = Some ty }

let unsafe_result f =
  match f () with Ok x -> x | Error _ -> failwith "substituted away"

let () =
  section "type functions";
  (* A type function whose parameter has a kind that a later substitution
     substitutes still applies to its argument. *)
  let a =
    Btype.newgenty
      (Tvar
         { name = Some "a";
           jkind =
             Btype.Jkind0.of_const ~annotation:None ~why:Imported
               ~quality:Not_best ~ran_out_of_fuel_during_normalize:false
               (Btype.Jkind0.Const.of_path (Pident k))
         })
  in
  let body = Btype.newgenty (Tconstr (Predef.path_list, [a], ref Mnil)) in
  let s1 =
    Subst.Unsafe.add_type_function (Pident t) ~params:[a] ~body
      (Subst.unsafe Subst.identity)
  in
  let s2 =
    Subst.Unsafe.add_jkind_path (Pident k) (Pident k1)
      (Subst.unsafe Subst.identity)
  in
  let s = unsafe_result (fun () -> Subst.Unsafe.compose s1 s2) in
  let decl =
    decl_with_manifest
      (Btype.newgenty (Tconstr (Pident t, [Predef.type_int], ref Mnil)))
  in
  Printf.printf "int t, with t a type function then its kind substituted: %s\n"
    (manifest_to_string
       (unsafe_result (fun () -> Subst.Unsafe.type_declaration s decl)));
  (* The arguments of a type function are substituted first. *)
  let t_of ty = Btype.newgenty (Tconstr (Pident t, [ty], ref Mnil)) in
  Printf.printf "int t t, with t a type function: %s\n"
    (manifest_to_string
       (unsafe_result (fun () ->
            Subst.Unsafe.type_declaration s1
              (decl_with_manifest (t_of (t_of Predef.type_int))))));
  (* A type function replacing a type by an unboxed type doesn't replace the
     unboxed version of the type. *)
  let unboxed p =
    Btype.newgenty (Tconstr (Path.unboxed_version p, [], ref Mnil))
  in
  let s =
    Subst.Unsafe.add_type_function (Pident t) ~params:[]
      ~body:(unboxed (Pident u))
      (Subst.unsafe Subst.identity)
  in
  Printf.printf "t#, with t replaced by u#: %s\n"
    (match
       outcome (fun () ->
           Subst.Unsafe.type_declaration s
             (decl_with_manifest (unboxed (Pident t))))
     with
    | s -> s
    | exception Subst.Not_path -> "Not_path")

let () =
  section "unboxed versions replaced on their own";
  (* [Unsafe.add_type_path] can replace [t#] and not [t], which the compiler
     never does. *)
  let unboxed p =
    Btype.newgenty (Tconstr (Path.unboxed_version p, [], ref Mnil))
  in
  let s1 =
    Subst.Unsafe.add_type_path
      (Path.unboxed_version (Pident t))
      (Path.unboxed_version (Pident u))
      (Subst.unsafe Subst.identity)
  in
  let s2 = Subst.unsafe (Subst.add_type v (Pident w) Subst.identity) in
  let apply s =
    manifest_to_string
      (unsafe_result (fun () ->
           Subst.Unsafe.type_declaration s
             (decl_with_manifest (unboxed (Pident t)))))
  in
  Printf.printf "t#, replaced by u#: %s\n" (apply s1);
  (* CR-someday: [compose] drops the replacements of unboxed versions on their
     own, so that applying [compose s1 s2] isn't applying [s1] then [s2]: this
     should be [u#]. *)
  Printf.printf "t#, replaced by u#, then v by w: %s\n"
    (apply (unsafe_result (fun () -> Subst.Unsafe.compose s1 s2)))

let () =
  section "type functions with polymorphic variants";
  (* Applying a type function copies its body: the copy shares nothing with it,
     and a variant that occurs twice in the body has one copy. *)
  let a = Btype.newgenvar (Jkind.Builtin.value ~why:(Unknown "test")) in
  let variant =
    Btype.newgenty
      (Tvariant
         (create_row
            ~fields:["A", rf_present (Some a)]
            ~more:(Btype.newgenty Tnil) ~closed:true ~fixed:None ~name:None))
  in
  let body = Btype.newgenty (Ttuple [None, variant; None, variant]) in
  let s =
    Subst.Unsafe.add_type_function (Pident t) ~params:[a] ~body
      (Subst.unsafe Subst.identity)
  in
  let decl =
    decl_with_manifest
      (Btype.newgenty (Tconstr (Pident t, [Predef.type_int], ref Mnil)))
  in
  let decl' = unsafe_result (fun () -> Subst.Unsafe.type_declaration s decl) in
  Printf.printf "int t: %s\n" (manifest_to_string decl');
  match get_desc (Option.get decl'.type_manifest) with
  | Ttuple [(_, v1); (_, v2)] ->
    let more ty =
      match get_desc ty with Tvariant row -> row_more row | _ -> assert false
    in
    Printf.printf "one copy: %b, row variable shared with the body: %b\n"
      (eq_type v1 v2)
      (eq_type (more v1) (more variant))
  | _ -> assert false

let () =
  section "kinds";
  let kind_decl p =
    match fst (typecheck "kind_ k = value") with
    | [Sig_jkind (id, jd, vis)] ->
      id, { jd with jkind_manifest = (jkind_decl p).jkind_manifest }, vis
    | _ -> assert false
  in
  let manifest_path = function
    | Sig_jkind
        (_, { jkind_manifest = Some { base = Kconstr (p, _, _); _ }; _ }, _) ->
      name p
    | _ -> "?"
  in
  let apply s p =
    let id, jd, vis = kind_decl p in
    manifest_path
      (unsafe_result (fun () ->
           Subst.Unsafe.signature_item Keep s (Sig_jkind (id, jd, vis))))
  in
  (* A kind replaced by a constant kind, whose kind constructor a later
     substitution substitutes. *)
  let s1 =
    Subst.Unsafe.add_jkind (Pident k)
      (Option.get (jkind_decl (Pident k1)).jkind_manifest)
      (Subst.unsafe Subst.identity)
  in
  let s2 =
    Subst.Unsafe.add_jkind_path (Pident k1) (Pident k2)
      (Subst.unsafe Subst.identity)
  in
  Printf.printf "k, replaced by k1, then k1 by k2: %s\n"
    (apply (unsafe_result (fun () -> Subst.Unsafe.compose s1 s2)) (Pident k));
  (* The kind [M.k] is not the module [M.k]. *)
  let s =
    Subst.Unsafe.add_module_path
      (Pdot (Pident m, "k"))
      (Pident o)
      (Subst.unsafe Subst.identity)
  in
  Printf.printf "M.k, with a module M.k replaced: %s\n"
    (apply s (Pdot (Pident m, "k")));
  (* The kinds of a module follow it when it is replaced. *)
  let s = Subst.add_module m (Pident n) Subst.identity in
  Printf.printf "M.k, with the module M replaced by N: %s\n"
    (apply s (Pdot (Pident m, "k")));
  (* The same, in the kind of a type. *)
  let env = Lazy.force Env.initial in
  let m_k : jkind_const_desc_lr =
    { base = Kconstr (Pdot (Pident m, "k"), Jkind_types.Scannable_axes.max, Id);
      mod_bounds = Btype.Jkind0.Mod_bounds.max;
      with_bounds = No_with_bounds
    }
  in
  let jkind : jkind_l =
    Btype.Jkind0.of_const ~annotation:None ~why:Imported ~quality:Not_best
      ~ran_out_of_fuel_during_normalize:false
      (Btype.Jkind0.Const.disallow_right m_k)
  in
  let decl = decl_with_manifest Predef.type_int in
  Format.printf "a type of kind M.k, with the module M replaced by N: %a@."
    (Format_doc.compat (Jkind.format env))
    (Subst.type_declaration s { decl with type_jkind = jkind }).type_jkind

let () =
  section "kinds replaced by constant kinds";
  (* Replacing [k] by the constant kind [any mod global] in [k addressable mod
     (the bounds of immutable_data)], restricted to some scannable axes: the
     operator, the axes and the mod bounds apply to the constant kind, which
     keeps its own mod bounds too. *)
  let env = Lazy.force Env.initial in
  let module C = Btype.Jkind0.Const in
  let any_mod_global =
    match fst (typecheck "kind_ g = any mod global") with
    | [Sig_jkind (_, { jkind_manifest = Some c; _ }, _)] -> c
    | _ -> assert false
  in
  let immutable = C.Builtin.immutable_data.jkind.mod_bounds in
  let applied : jkind_const_desc_lr =
    { base =
        Kconstr (Pident k, Jkind_types.Scannable_axes.value_axes, Addressable);
      mod_bounds = immutable;
      with_bounds = No_with_bounds
    }
  in
  let s =
    Subst.Unsafe.add_jkind (Pident k) any_mod_global
      (Subst.unsafe Subst.identity)
  in
  let id, jd, vis =
    match fst (typecheck "kind_ j = value") with
    | [Sig_jkind (id, jd, vis)] -> id, jd, vis
    | _ -> assert false
  in
  (match
     unsafe_result (fun () ->
         Subst.Unsafe.signature_item Keep s
           (Sig_jkind (id, { jd with jkind_manifest = Some applied }, vis)))
   with
  | Sig_jkind (_, { jkind_manifest = Some c; _ }, _) ->
    let jkind : jkind_l =
      Btype.Jkind0.of_const ~annotation:None ~why:Imported ~quality:Not_best
        ~ran_out_of_fuel_during_normalize:false (C.disallow_right c)
    in
    Format.printf "kind: %a@." (Format_doc.compat (Jkind.format env)) jkind
  | _ -> assert false);
  (* The same, in the kind of a type. *)
  let decl = decl_with_manifest Predef.type_int in
  let jkind : jkind_l =
    Btype.Jkind0.of_const ~annotation:None ~why:Imported ~quality:Not_best
      ~ran_out_of_fuel_during_normalize:false (C.disallow_right applied)
  in
  let decl' =
    unsafe_result (fun () ->
        Subst.Unsafe.type_declaration s { decl with type_jkind = jkind })
  in
  Format.printf "kind of a type: %a@."
    (Format_doc.compat (Jkind.format env))
    decl'.type_jkind

let () =
  section "unsafe mode crossing";
  (* The with-bounds of a declaration allowed any mode crossing are substituted,
     in records, variants and unboxed records. *)
  let sg, _ =
    typecheck
      "type u module type I = sig type r : value mod contended with u = { \
       mutable x : int } [@@unsafe_allow_any_mode_crossing] type v : value mod \
       contended with u = A of { mutable x : int } \
       [@@unsafe_allow_any_mode_crossing] type b : value mod contended with u \
       = #{ x : int array } [@@unsafe_allow_any_mode_crossing] end"
  in
  let u_id =
    match sg with Sig_type (id, _, _, _) :: _ -> id | _ -> assert false
  in
  let items =
    match sg with
    | [_; Sig_modtype (_, { mtd_type = Some (Mty_signature items); _ }, _)] ->
      items
    | _ -> assert false
  in
  let s = Subst.add_type u_id (Pident w) Subst.identity in
  List.iter
    (function
      | Sig_type (id, decl, _, _) -> (
        let umc =
          match decl.type_kind with
          | Type_variant (_, _, umc)
          | Type_record (_, _, umc)
          | Type_record_unboxed_product (_, _, umc) ->
            umc
          | _ -> None
        in
        match umc with
        | Some { unsafe_with_bounds; _ } ->
          Format.printf "%s: %a@." (Ident.name id)
            (Format_doc.compat Jkind.With_bounds.format)
            unsafe_with_bounds
        | None -> Printf.printf "%s: no unsafe mode crossing\n" (Ident.name id))
      | _ -> ())
    (Subst.signature Keep s items)
