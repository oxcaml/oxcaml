open Flambda2_bound_identifiers
open Flambda2_identifiers
open Flambda2_kinds
open Flambda2_nominal
open Flambda2_numbers
open Flambda2_term_basics
module K = Flambda_kind
module T = Flambda2_types
module TE = T.Typing_env

let create_env () =
  let resolver _ = None in
  TE.create ~resolver ~machine_width:Sixty_four

let test_meet_chains_two_vars () =
  let env = create_env () in
  let var1 = Variable.create "var1" K.value in
  let var1' = Bound_var.create var1 Flambda_debug_uid.none Name_mode.normal in
  let env = TE.add_definition env (Bound_name.create_var var1') K.value in
  let env =
    TE.add_equation env (Name.var var1)
      (T.immutable_block ~is_unique:false Tag.zero
         ~shape:(K.Block_shape.Scannable Value_only) Alloc_mode.For_types.heap
         ~fields:[T.any_tagged_immediate] ~machine_width:Sixty_four)
  in
  let var2 = Variable.create "var2" K.value in
  let var2' = Bound_var.create var2 Flambda_debug_uid.none Name_mode.normal in
  let env = TE.add_definition env (Bound_name.create_var var2') K.value in
  let first_type_for_var2 = T.alias_type_of K.value (Simple.var var1) in
  let env = TE.add_equation env (Name.var var2) first_type_for_var2 in
  let symbol =
    Symbol.create
      (Current_unit.get_cu_exn ())
      (Linkage_name.of_string "my_symbol")
  in
  let env = TE.add_definition env (Bound_name.create_symbol symbol) K.value in
  Format.eprintf "Initial situation:@ %a\n%!" TE.print env;
  let new_type_for_var2 = T.alias_type_of K.value (Simple.symbol symbol) in
  Format.eprintf "New knowledge:@ %a : %a\n%!" Variable.print var2 T.print
    new_type_for_var2;
  match T.meet env first_type_for_var2 new_type_for_var2 with
  | Bottom -> assert false
  | Ok (meet_ty, env) ->
    Format.eprintf "Extended env:@ %a\n%!" TE.print env;
    let env = TE.add_equation env (Name.var var2) meet_ty in
    Format.eprintf "Final situation:@ %a\n%!" TE.print env

let test_meet_chains_three_vars () =
  let env = create_env () in
  let var1 = Variable.create "var1" K.value in
  let var1' = Bound_var.create var1 Flambda_debug_uid.none Name_mode.normal in
  let env = TE.add_definition env (Bound_name.create_var var1') K.value in
  let env =
    TE.add_equation env (Name.var var1)
      (T.immutable_block ~is_unique:false Tag.zero
         ~shape:(K.Block_shape.Scannable Value_only) Alloc_mode.For_types.heap
         ~fields:[T.any_tagged_immediate] ~machine_width:Sixty_four)
  in
  let var2 = Variable.create "var2" K.value in
  let var2' = Bound_var.create var2 Flambda_debug_uid.none Name_mode.normal in
  let env = TE.add_definition env (Bound_name.create_var var2') K.value in
  let first_type_for_var2 = T.alias_type_of K.value (Simple.var var1) in
  let env = TE.add_equation env (Name.var var2) first_type_for_var2 in
  let var3 = Variable.create "var3" K.value in
  let var3' = Bound_var.create var3 Flambda_debug_uid.none Name_mode.normal in
  let env = TE.add_definition env (Bound_name.create_var var3') K.value in
  let first_type_for_var3 = T.alias_type_of K.value (Simple.var var2) in
  let env = TE.add_equation env (Name.var var3) first_type_for_var3 in
  let symbol =
    Symbol.create
      (Current_unit.get_cu_exn ())
      (Linkage_name.of_string "my_symbol")
  in
  let env = TE.add_definition env (Bound_name.create_symbol symbol) K.value in
  Format.eprintf "Initial situation:@ %a\n%!" TE.print env;
  let new_type_for_var3 = T.alias_type_of K.value (Simple.symbol symbol) in
  Format.eprintf "New knowledge:@ %a : %a\n%!" Variable.print var3 T.print
    new_type_for_var3;
  match T.meet env first_type_for_var3 new_type_for_var3 with
  | Bottom -> assert false
  | Ok (meet_ty, env) ->
    Format.eprintf "Extended env:@ %a\n%!" TE.print env;
    let env = TE.add_equation env (Name.var var3) meet_ty in
    Format.eprintf "Final situation:@ %a\n%!" TE.print env

let meet_variants_don't_lose_aliases () =
  let env = create_env () in
  let define env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') K.value
  in
  let defines env l = List.fold_left define env l in
  let vx = Variable.create "x" K.value in
  let vy = Variable.create "y" K.value in
  let va = Variable.create "a" K.value in
  let vb = Variable.create "b" K.value in
  let v_variant = Variable.create "variant" K.value in
  let env = defines env [vx; vy; va; vb; v_variant] in
  let const_ctors = T.bottom K.naked_immediate in
  let ty1 =
    let non_const_ctors =
      Tag.Scannable.Map.of_list
        [ ( Tag.Scannable.create_exn 0,
            ( K.Block_shape.Scannable Value_only,
              [T.alias_type_of K.value (Simple.var vx)] ) );
          ( Tag.Scannable.create_exn 1,
            ( K.Block_shape.Scannable Value_only,
              [T.alias_type_of K.value (Simple.var vy)] ) ) ]
    in
    T.variant ~const_ctors ~non_const_ctors Alloc_mode.For_types.heap
      ~machine_width:Sixty_four ~is_int:None ~get_tag:None
      ~extensions:No_extensions
  in
  let ty2 =
    let non_const_ctors =
      Tag.Scannable.Map.of_list
        [ ( Tag.Scannable.create_exn 0,
            ( K.Block_shape.Scannable Value_only,
              [T.alias_type_of K.value (Simple.var va)] ) );
          ( Tag.Scannable.create_exn 1,
            ( K.Block_shape.Scannable Value_only,
              [T.alias_type_of K.value (Simple.var vb)] ) ) ]
    in
    T.variant ~const_ctors ~non_const_ctors Alloc_mode.For_types.heap
      ~machine_width:Sixty_four ~is_int:None ~get_tag:None
      ~extensions:No_extensions
  in
  match T.meet env ty1 ty2 with
  | Bottom -> assert false
  | Ok (meet_ty, env) ->
    Format.eprintf "@[<hov 2>Meet:@ %a@ /\\@ %a =>@ %a +@ %a@]@." T.print ty1
      T.print ty2 T.print meet_ty TE.print env;
    (* Env extension should be empty *)
    let env = TE.add_equation env (Name.var v_variant) meet_ty in
    let v_naked = Variable.create "naked" K.naked_immediate in
    let bv_naked =
      Bound_var.create v_naked Flambda_debug_uid.none Name_mode.normal
    in
    let env =
      TE.add_definition env (Bound_name.create_var bv_naked) K.naked_immediate
    in
    let env =
      TE.add_get_tag_relation env (Name.var v_naked)
        ~scrutinee:(Simple.var v_variant)
    in
    let t_tag_1 = T.this_naked_immediate (Target_ocaml_int.one Sixty_four) in
    let env = TE.add_equation env (Name.var v_naked) t_tag_1 in
    let tag_meet_ty = TE.find env (Name.var v_naked) (Some K.naked_immediate) in
    assert (T.Equal_types_for_debug.equal_type env tag_meet_ty t_tag_1);
    let expected_ty =
      let non_const_ctors =
        Tag.Scannable.Map.of_list
          [ ( Tag.Scannable.create_exn 1,
              ( K.Block_shape.Scannable Value_only,
                [T.alias_type_of K.value (Simple.var vb)] ) ) ]
      in
      T.variant ~const_ctors ~non_const_ctors Alloc_mode.For_types.heap
        ~machine_width:Sixty_four ~is_int:None ~get_tag:None
        ~extensions:No_extensions
    in
    let meet_ty = TE.find env (Name.var v_variant) (Some K.value) in
    assert (T.Equal_types_for_debug.equal_type env meet_ty expected_ty);
    Format.eprintf "@[<hov 2>meet:@ %a@]@.@[<hov 2>env:@ %a@]@." T.print
      tag_meet_ty TE.print env

let test_join_with_extensions () =
  let define ?(kind = K.value) env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') kind
  in
  let env = create_env () in
  let y = Variable.create "y" K.value in
  let x = Variable.create "x" K.value in
  let a = Variable.create "a" K.naked_immediate in
  let b = Variable.create "b" K.naked_immediate in
  let env = define env y in
  let env = define env x in
  let env = define ~kind:K.naked_immediate env a in
  let env = define ~kind:K.naked_immediate env b in
  let tag_0 = Tag.Scannable.zero in
  let tag_1 = Option.get (Tag.Scannable.of_tag (Tag.create_exn 1)) in
  let make ty =
    T.variant
      ~const_ctors:(T.bottom K.naked_immediate)
      ~non_const_ctors:
        (Tag.Scannable.Map.of_list
           [ tag_0, (K.Block_shape.Scannable Value_only, [ty]);
             tag_1, (K.Block_shape.Scannable Value_only, []) ])
      Alloc_mode.For_types.heap ~machine_width:Sixty_four ~is_int:None
      ~get_tag:None ~extensions:No_extensions
  in
  let env = TE.add_equation env (Name.var y) (make (T.unknown K.value)) in
  let scope = TE.current_scope env in
  let scoped_env = TE.increment_scope env in
  let left_env =
    TE.add_equation scoped_env (Name.var x)
      (T.tagged_immediate_alias_to ~naked_immediate:a)
  in
  let right_env =
    TE.add_equation scoped_env (Name.var x)
      (T.tagged_immediate_alias_to ~naked_immediate:b)
  in
  let ty_a = make (T.tagged_immediate_alias_to ~naked_immediate:a) in
  let ty_b = make (T.tagged_immediate_alias_to ~naked_immediate:b) in
  let left_env = TE.add_equation left_env (Name.var y) ty_a in
  let right_env =
    match T.meet right_env ty_a ty_b with
    | Ok (ty, right_env) -> TE.add_equation right_env (Name.var y) ty
    | Bottom -> assert false
  in
  Format.eprintf "Left:@.%a@." TE.print left_env;
  Format.eprintf "Right:@.%a@." TE.print right_env;
  let joined_env, _analysis =
    T.cut_and_n_way_join scoped_env
      [ left_env, Apply_cont_rewrite_id.create (), Inlinable;
        right_env, Apply_cont_rewrite_id.create (), Inlinable ]
      ~params:Bound_parameters.empty ~cut_after:scope
      ~extra_allowed_names:Name_occurrences.empty
      ~extra_lifted_consts_in_use_envs:Symbol.Set.empty
  in
  Format.eprintf "Res:@.%a@." TE.print joined_env

let test_join_with_complex_extensions () =
  let define ?(kind = K.value) env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') kind
  in
  let env = create_env () in
  let y = Variable.create "y" K.value in
  let x = Variable.create "x" K.value in
  let w = Variable.create "w" K.value in
  let z = Variable.create "z" K.value in
  let a = Variable.create "a" K.naked_immediate in
  let b = Variable.create "b" K.naked_immediate in
  let c = Variable.create "c" K.naked_immediate in
  let d = Variable.create "d" K.naked_immediate in
  let env = define env z in
  let env = define env x in
  let env = define env y in
  let env = define env w in
  let env = define ~kind:K.naked_immediate env a in
  let env = define ~kind:K.naked_immediate env b in
  let env = define ~kind:K.naked_immediate env c in
  let env = define ~kind:K.naked_immediate env d in
  let tag_0 = Tag.Scannable.zero in
  let tag_1 = Option.get (Tag.Scannable.of_tag (Tag.create_exn 1)) in
  let make tys =
    T.variant
      ~const_ctors:(T.bottom K.naked_immediate)
      ~non_const_ctors:
        (Tag.Scannable.Map.of_list
           [ tag_0, (K.Block_shape.Scannable Value_only, tys);
             tag_1, (K.Block_shape.Scannable Value_only, []) ])
      Alloc_mode.For_types.heap ~machine_width:Sixty_four ~is_int:None
      ~get_tag:None ~extensions:No_extensions
  in
  let env =
    TE.add_equation env (Name.var z)
      (make [T.unknown K.value; T.unknown K.value])
  in
  let scope = TE.current_scope env in
  let scoped_env = TE.increment_scope env in
  let left_env =
    TE.add_equation scoped_env (Name.var x)
      (T.tagged_immediate_alias_to ~naked_immediate:a)
  in
  let left_env =
    TE.add_equation left_env (Name.var y)
      (T.tagged_immediate_alias_to ~naked_immediate:a)
  in
  let left_env =
    TE.add_equation left_env (Name.var w)
      (T.tagged_immediate_alias_to ~naked_immediate:a)
  in
  let right_env =
    TE.add_equation scoped_env (Name.var x)
      (T.tagged_immediate_alias_to ~naked_immediate:b)
  in
  let right_env =
    TE.add_equation right_env (Name.var y)
      (T.tagged_immediate_alias_to ~naked_immediate:c)
  in
  let right_env =
    TE.add_equation right_env (Name.var w)
      (T.tagged_immediate_alias_to ~naked_immediate:d)
  in
  let ty_a =
    make
      [ T.tagged_immediate_alias_to ~naked_immediate:b;
        T.tagged_immediate_alias_to ~naked_immediate:b ]
  in
  let ty_b =
    make
      [ T.tagged_immediate_alias_to ~naked_immediate:c;
        T.tagged_immediate_alias_to ~naked_immediate:d ]
  in
  let left_env = TE.add_equation left_env (Name.var z) ty_a in
  let right_env =
    match T.meet right_env ty_a ty_b with
    | Ok (ty, right_env) -> TE.add_equation right_env (Name.var z) ty
    | Bottom -> assert false
  in
  Format.eprintf "Left:@.%a@." TE.print left_env;
  Format.eprintf "Right:@.%a@." TE.print right_env;
  let joined_env, _analysis =
    T.cut_and_n_way_join scoped_env
      [ left_env, Apply_cont_rewrite_id.create (), Inlinable;
        right_env, Apply_cont_rewrite_id.create (), Inlinable ]
      ~params:Bound_parameters.empty ~cut_after:scope
      ~extra_allowed_names:Name_occurrences.empty
      ~extra_lifted_consts_in_use_envs:Symbol.Set.empty
  in
  Format.eprintf "Res:@.%a@." TE.print joined_env

let test_join_inverse_relation_not_in_all_envs () =
  (* This test checks that the join does not recover an inverse relation for a
     variable that is not defined in all the joined environments.

     We join three environments. In the first two, we have (for different values
     of tags [Ti] and [Tj]):

     y: Block (T0 [(= a)])

     a: Block (get_tag tag) (Ti [(= u)] (u: (= i))) (Tj [(= u)] (u: (= j)))

     tag: { i j } (%get_tag a)

     u: Tagged_immediate Unknown

     In the third environment we have:

     y: Tagged_immediate Unknown

     u: Tagged_immediate Unknown

     and neither [a] nor [tag] are defined. [u] is defined in all of the
     environments.

     We can't import the equation on `tag` after the join: doing so would
     propagate the fact that [a] is a block and, through the [meet], that [u] is
     one of the four possible values for [i] and [j] in the first two
     environments. *)
  let machine_width : Target_system.Machine_width.t = Sixty_four in
  let define ?(kind = K.value) env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') kind
  in
  let add_equation env v ty = TE.add_equation env (Name.var v) ty in
  let equals v = T.alias_type_of K.value (Simple.var v) in
  let imms l =
    T.these_tagged_immediates
      (Target_ocaml_int.Set.of_list
         (List.map (Target_ocaml_int.of_int machine_width) l))
  in
  let variant fields_by_tag =
    T.variant
      ~const_ctors:(T.bottom K.naked_immediate)
      ~non_const_ctors:
        (Tag.Scannable.Map.of_list
           (List.map
              (fun (tag, field) ->
                ( Tag.Scannable.create_exn tag,
                  (K.Block_shape.Scannable Value_only, [field]) ))
              fields_by_tag))
      Alloc_mode.For_types.heap ~machine_width ~is_int:None ~get_tag:None
      ~extensions:No_extensions
  in
  let env = create_env () in
  let u = Variable.create "u" K.value in
  let y = Variable.create "y" K.value in
  let env = define env u in
  let env = define env y in
  let scope = TE.current_scope env in
  let scoped_env = TE.increment_scope env in
  let naked_imms l =
    T.these_naked_immediates
      (Target_ocaml_int.Set.of_list
         (List.map (Target_ocaml_int.of_int machine_width) l))
  in
  let env_with_block tags =
    let a = Variable.create "a" K.value in
    let tag = Variable.create "tag" K.naked_immediate in
    let env = define scoped_env a in
    let env = define ~kind:K.naked_immediate env tag in
    let env =
      add_equation env a (variant (List.map (fun tag -> tag, equals u) tags))
    in
    let env =
      TE.add_get_tag_relation env (Name.var tag) ~scrutinee:(Simple.var a)
    in
    (* This meet creates the env extensions on the type of [a]. *)
    let env =
      add_equation env a (variant (List.map (fun tag -> tag, imms [tag]) tags))
    in
    let env = add_equation env tag (naked_imms tags) in
    add_equation env y (variant [0, equals a])
  in
  let env1 = env_with_block [0; 1] in
  let env2 = env_with_block [2; 3] in
  let env3 = add_equation scoped_env y (imms [0]) in
  Format.eprintf "First:@.%a@." TE.print env1;
  Format.eprintf "Second:@.%a@." TE.print env2;
  Format.eprintf "Third:@.%a@." TE.print env3;
  let joined_env, _analysis =
    T.cut_and_n_way_join scoped_env
      [ env1, Apply_cont_rewrite_id.create (), Inlinable;
        env2, Apply_cont_rewrite_id.create (), Inlinable;
        env3, Apply_cont_rewrite_id.create (), Inlinable ]
      ~params:Bound_parameters.empty ~cut_after:scope
      ~extra_allowed_names:Name_occurrences.empty
      ~extra_lifted_consts_in_use_envs:Symbol.Set.empty
  in
  Format.eprintf "Res:@.%a@." TE.print joined_env;
  (* [u] is unconstrained in the third environment: it can be [4]. *)
  match T.meet joined_env (equals u) (imms [4]) with
  | Ok _ -> ()
  | Bottom ->
    Misc.fatal_errorf "Join incorrectly restricted the type of %a"
      Variable.print u

let test_meet_two_blocks () =
  let define env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') K.value
  in
  let defines env l = List.fold_left define env l in
  let env = create_env () in
  let block1 = Variable.create "block1" K.value in
  let field1 = Variable.create "field1" K.value in
  let block2 = Variable.create "block2" K.value in
  let field2 = Variable.create "field2" K.value in
  let env = defines env [block1; block2; field1; field2] in
  let env =
    TE.add_equation env (Name.var block1)
      (T.immutable_block ~is_unique:false Tag.zero
         ~shape:(K.Block_shape.Scannable Value_only) Alloc_mode.For_types.heap
         ~fields:[T.alias_type_of K.value (Simple.var field1)]
         ~machine_width:Sixty_four)
  in
  let env =
    TE.add_equation env (Name.var block2)
      (T.immutable_block ~is_unique:false Tag.zero
         ~shape:(K.Block_shape.Scannable Value_only) Alloc_mode.For_types.heap
         ~fields:[T.alias_type_of K.value (Simple.var field2)]
         ~machine_width:Sixty_four)
  in
  (* let test b1 b2 env =
   *   let eq_block2 = T.alias_type_of K.value (Simple.var b2) in
   *   let env =
   *     TE.add_equation env (Name.var b1) eq_block2
   *   in
   *   Format.eprintf "Res:@ %a@.@."
   *     TE.print env
   * in
   * test block1 block2 env;
   * test block2 block1 env; *)
  let f b1 b2 =
    match
      T.meet env
        (T.alias_type_of K.value (Simple.var b1))
        (T.alias_type_of K.value (Simple.var b2))
    with
    | Bottom -> assert false
    | Ok (t, env) ->
      Format.eprintf "Res:@ %a@.Env:@.%a@.@." T.print t TE.print env
  in
  f block1 block2;
  f block2 block1

let test_meet_recover_alias () =
  (* This test checks that we properly discover alias types when adding
     equations, even after a meet.

     If we have:

     x: (Variant (blocks {tag_0}) (tagged_imms ((= #0))))

     and we add:

     x: (Variant (blocks ⊥) (tagged_imms ⊤))

     we should get:

     x: (= 0) *)
  let define env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') K.value
  in
  let env = create_env () in
  let x = Variable.create "x" K.value in
  let env = define env x in
  let existing_ty =
    T.variant Alloc_mode.For_types.heap
      ~const_ctors:(T.this_naked_immediate (Target_ocaml_int.zero Sixty_four))
      ~non_const_ctors:
        (Tag.Scannable.Map.of_list
           [Tag.Scannable.zero, (K.Block_shape.Scannable Value_only, [])])
      ~machine_width:Sixty_four ~is_int:None ~get_tag:None
      ~extensions:No_extensions
  in
  Format.eprintf "@[<hov 2>first type:@ %a@]@." T.print existing_ty;
  let env = TE.add_equation env (Name.var x) existing_ty in
  Format.eprintf "@[<hov 2>second type:@ %a@]@." T.print T.any_tagged_immediate;
  let env = TE.add_equation env (Name.var x) T.any_tagged_immediate in
  let meet_ty = TE.find env (Name.var x) (Some K.value) in
  (* CR bclement: we would like an assertion that [meet_ty] is [(= 0)] here, but
     the required functions for this are not exposed. *)
  Format.eprintf "@[<hov 2>after meet:@ %a@]@." T.print meet_ty

let test_meet_bottom_after_alias () =
  (* This test checks that we discover bottom if we meet an alias to a constant
     with an incompatible type.

     If we have:

     x: { -1, 0, 1 }

     and we add:

     x: (= 3)

     we should get:

     ⊥ *)
  let define env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') K.value
  in
  let env = create_env () in
  let x = Variable.create "x" K.value in
  let env = define env x in
  let existing_ty =
    T.these_tagged_immediates
      (Target_ocaml_int.zero_one_and_minus_one Sixty_four)
  in
  Format.eprintf "@[<hov 2>first type:@ %a@]@." T.print existing_ty;
  let env = TE.add_equation env (Name.var x) existing_ty in
  let new_ty =
    T.alias_type_of K.value
      (Simple.const_int_of_kind ~machine_width:Sixty_four K.value 3)
  in
  Format.eprintf "@[<hov 2>second type:@ %a@]@." T.print new_ty;
  let env = TE.add_equation env (Name.var x) new_ty in
  let meet_ty = TE.find env (Name.var x) (Some K.value) in
  Format.eprintf "@[<hov 2>after meet:@ %a@]@." T.print meet_ty;
  assert (T.is_bottom env meet_ty)

let test_meet_array_element_kinds () =
  let env = create_env () in
  let define ?(kind = K.value) env v =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') kind
  in
  let join ty1 ty2 =
    let kind = T.kind ty1 in
    let x = Variable.create "x" kind in
    let env = define ~kind env x in
    let scope = TE.current_scope env in
    let scoped_env = TE.increment_scope env in
    let env1 = TE.add_equation scoped_env (Name.var x) ty1 in
    let env2 = TE.add_equation scoped_env (Name.var x) ty2 in
    let env, _ =
      T.cut_and_n_way_join scoped_env
        [ env1, Apply_cont_rewrite_id.create (), Inlinable;
          env2, Apply_cont_rewrite_id.create (), Inlinable ]
        ~params:Bound_parameters.empty ~cut_after:scope
        ~extra_allowed_names:Name_occurrences.empty
        ~extra_lifted_consts_in_use_envs:Symbol.Set.empty
    in
    TE.find env (Name.var x) (Some kind)
  in
  let machine_width = TE.machine_width env in
  let immutable_array ?(alloc_mode = Alloc_mode.For_types.heap) kind =
    T.immutable_array ~element_kind:(Ok kind)
      ~fields:[T.unknown_with_subkind ~machine_width kind]
      alloc_mode ~machine_width
  in
  let mutable_array ?(alloc_mode = Alloc_mode.For_types.heap) kind =
    T.mutable_array ~element_kind:(Ok kind) ~length:T.any_tagged_immediate
      alloc_mode
  in
  let unknown_array ?alloc_mode kind =
    join (mutable_array ?alloc_mode kind) (immutable_array ?alloc_mode kind)
  in
  let left_ty = unknown_array K.With_subkind.any_value in
  let right_ty =
    immutable_array
      ~alloc_mode:(Alloc_mode.For_types.local ())
      K.With_subkind.naked_float
  in
  Format.eprintf
    "@[<v>The meet of:@ @;<1 2>@[%a@]@ @ and@ @;<1 2>@[%a@]@ @ is:@]@." T.print
    left_ty T.print right_ty;
  (* We expect this to be bottom, but it used to be a bogus array with an empty
     element kind but non-empty fields. *)
  match T.meet env left_ty right_ty with
  | Bottom -> Format.eprintf "@.Bottom@."
  | Ok (meet_ty, _env) -> Format.eprintf "@[<v>@;<1 2>%a@]@.@." T.print meet_ty

let test_make_suitable_with_removed_alias () =
  (* This test is ensuring that [make_suitable_environment] does not
     accidentally lose aliases for removed variables that are only reachable
     through value slots.

     Specifically, we test that making the following environment:

     f: Closure { value_slot : (= vs) }

     vs: (= x)

     suitable for a context where only [f] and [x] are available correctly
     results in a type for [f] that is:

     f: Closure { value_slot : (= x) }

     and not

     f: Closure { value_slot : T } *)
  let initial_env = create_env () in
  let define ?(kind = K.value) v env =
    let v' = Bound_var.create v Flambda_debug_uid.none Name_mode.normal in
    TE.add_definition env (Bound_name.create_var v') kind
  in
  let add_equation v ty env = TE.add_equation env (Name.var v) ty in
  let equals ?(kind = K.value) v = T.alias_type_of kind (Simple.var v) in
  let f = Variable.create "f" K.value in
  let x = Variable.create "x" K.value in
  let outer_env = initial_env |> define f |> define x in
  let vs = Variable.create "vs" K.value in
  let function_slot =
    Function_slot.create
      (Current_unit.get_cu_exn ())
      ~name:"f" ~size:0 ~arity:Flambda_arity.nullary
  in
  let value_slot =
    Value_slot.create
      (Current_unit.get_cu_exn ())
      ~name:"vs" ~is_always_immediate:false K.value
  in
  let make_closure_type vs_type =
    T.exactly_this_closure function_slot
      ~all_function_slots_in_set:
        (Function_slot.Map.singleton function_slot
           Flambda2_lattices.Or_unknown.Unknown)
      ~all_closure_types_in_set:
        (Function_slot.Map.singleton function_slot
           (T.alias_type_of K.value (Simple.var f)))
      ~all_value_slots_in_set:(Value_slot.Map.singleton value_slot vs_type)
      Alloc_mode.For_types.heap
  in
  let env_removed_alias =
    outer_env |> define vs
    |> add_equation f (make_closure_type (equals vs))
    |> add_equation vs (equals x)
  in
  let env_direct_alias =
    outer_env |> add_equation f (make_closure_type (equals x))
  in
  let make_extension env =
    let teev =
      T.make_suitable_for_environment env (Everything_not_in outer_env)
        [Name.var f, TE.find env (Name.var f) (Some K.value)]
    in
    Format.eprintf
      "@[<v>The projection of:@ @;\
       <1 2>@[%a@]@ @ into environment@ @;\
       <1 2>@[%a@]@ @ is:@ @;\
       <1 2>@[%a@]@]@."
      TE.print env TE.print outer_env
      T.Typing_env_extension.With_extra_variables.print teev;
    let env' = TE.add_env_extension_with_extra_variables outer_env teev in
    let wrong_result msg =
      Misc.fatal_errorf
        "Expected type of value slot %a to be (= %a), but got: %t instead."
        Value_slot.print value_slot Variable.print x msg
    in
    match
      T.meet_project_value_slot_simple env' ~min_name_mode:Name_mode.normal
        (equals f) value_slot
    with
    | Known_result simple when Simple.equal simple (Simple.var x) -> ()
    | Known_result simple ->
      wrong_result (Format.dprintf "(= %a)" Simple.print simple)
    | Need_meet -> wrong_result (Format.dprintf "need meet")
    | Invalid -> wrong_result (Format.dprintf "invalid")
  in
  make_extension env_direct_alias;
  make_extension env_removed_alias

let () =
  let comp_unit = "Meet_test" |> Compilation_unit.of_string in
  let unit_info = Unit_info.make_dummy ~input_name:"meet_test" comp_unit in
  Env.set_current_unit unit_info;
  Format.eprintf "MEET CHAINS WITH TWO VARS@\n@.";
  test_meet_chains_two_vars ();
  Format.eprintf "@.MEET CHAINS WITH THREE VARS@\n@.";
  test_meet_chains_three_vars ();
  Format.eprintf "@.MEET VARIANT@\n@.";
  meet_variants_don't_lose_aliases ();
  Format.eprintf "@.MEET TWO BLOCKS@\n@.";
  test_meet_two_blocks ();
  Format.eprintf "@.MEET ALIAS TO RECOVER @\n@.";
  test_meet_recover_alias ();
  Format.eprintf "@.MEET BOTTOM AFTER ALIAS@\n@.";
  test_meet_bottom_after_alias ();
  Format.eprintf "@.JOIN WITH EXTENSIONS@\n@.";
  test_join_with_extensions ();
  Format.eprintf "@.JOIN WITH COMPLEX EXTENSIONS@\n@.";
  test_join_with_complex_extensions ();
  Format.eprintf "@.MEET ARRAY ELEMENT KINDS@\n@.";
  test_meet_array_element_kinds ();
  Format.eprintf "@.MAKE SUITABLE WITH REMOVED ALIASES@\n@.";
  test_make_suitable_with_removed_alias ();
  (* The output for the tests below depend on the n-way join being enabled. *)
  Format.eprintf "@.JOIN INVERSE RELATION NOT IN ALL ENVS@\n@.";
  let saved_join_algorithm = !Oxcaml_flags.Flambda2.join_algorithm in
  Oxcaml_flags.Flambda2.join_algorithm := Oxcaml_flags.Set Oxcaml_flags.N_way;
  Fun.protect
    ~finally:(fun () ->
      Oxcaml_flags.Flambda2.join_algorithm := saved_join_algorithm)
    test_join_inverse_relation_not_in_all_envs
