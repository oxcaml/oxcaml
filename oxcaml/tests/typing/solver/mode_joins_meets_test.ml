(* Joins and meets of mode variables, through [Mode]'s interface: their levels
   (which variables they contain, and whether generalizing, instantiating or
   lowering them reaches those variables), their bounds, and their descriptions.
   The cases use [Locality] for a single axis, and the products
   [With_regionality] and [With_locality], whose comonadic fragment of a join is
   a join and whose monadic fragment (ordered the other way) is a meet. Each
   line gives the case, the expected result and the actual result; the solver
   state and the extension are restored after each case. *)

open Mode
module W = With_regionality
module WL = With_locality

let with_mode_polymorphism f =
  let was_enabled = Language_extension.(is_at_least Mode_polymorphism Alpha) in
  Language_extension.(enable Mode_polymorphism Alpha);
  Fun.protect f ~finally:(fun () ->
      if not was_enabled then Language_extension.disable Mode_polymorphism)

let check name ~expected f =
  let s = Btype.snapshot () in
  let actual =
    Fun.protect
      ~finally:(fun () -> Btype.backtrack s)
      (fun () -> with_mode_polymorphism f)
  in
  Printf.printf "%s: expected %s, got %s\n" name expected actual

let bool = string_of_bool

let generic m = if W.check_generic m then "generic" else "not generic"

let fragments_generic (m : _ W.t) =
  let g b = if b then "generic" else "not generic" in
  Printf.sprintf "monadic %s, comonadic %s"
    (g (W.Monadic.check_generic m.monadic))
    (g (W.Comonadic.check_generic m.comonadic))

let () =
  check "a join of variables at level 0: at level 0" ~expected:"true" (fun () ->
      bool (W.check_const_or_level_0 (W.join [W.newvar 0; W.newvar 0])));
  check "a join of variables at levels 0 and 1: at level 0" ~expected:"false"
    (fun () ->
      bool (W.check_const_or_level_0 (W.join [W.newvar 0; W.newvar 1])));
  check "a join of variables at level 2, lowered to level 0: at level 0"
    ~expected:"true" (fun () ->
      let m = W.join [W.newvar 2; W.newvar 2] in
      W.update_level 0 m;
      bool (W.check_const_or_level_0 m));
  check "a meet of variables at level 2, lowered to level 0: at level 0"
    ~expected:"true" (fun () ->
      let m = W.meet [W.newvar 2; W.newvar 2] in
      W.update_level 0 m;
      bool (W.check_const_or_level_0 m))

let () =
  check "a join of variables at level 1, generalized at level 0"
    ~expected:"monadic generic, comonadic generic" (fun () ->
      let m = W.join [W.newvar 1; W.newvar 1] in
      W.generalize ~current_level:0 m;
      fragments_generic m);
  check "a meet of variables at level 1, generalized at level 0"
    ~expected:"monadic generic, comonadic generic" (fun () ->
      let m = W.meet [W.newvar 1; W.newvar 1] in
      W.generalize ~current_level:0 m;
      fragments_generic m);
  (* As for a single variable, [generalize_topology] moves the variables above
     every level. *)
  check
    "a join of variables at level 2, generalized at level 2 after \
     generalize_topology at level 0"
    ~expected:"monadic generic, comonadic generic" (fun () ->
      let m = W.join [W.newvar 2; W.newvar 2] in
      W.generalize_topology ~current_level:0 m;
      W.generalize ~current_level:2 m;
      fragments_generic m);
  check
    "a meet of variables at level 2, generalized at level 2 after \
     generalize_topology at level 0"
    ~expected:"monadic generic, comonadic generic" (fun () ->
      let m = W.meet [W.newvar 2; W.newvar 2] in
      W.generalize_topology ~current_level:0 m;
      W.generalize ~current_level:2 m;
      fragments_generic m);
  (* Structural generalization keeps unconstrained variables at the current
     level, and generalizes constrained ones. *)
  check "a join of unconstrained variables, generalized structurally"
    ~expected:"monadic not generic, comonadic not generic" (fun () ->
      let m = W.join [W.newvar 1; W.newvar 1] in
      W.generalize_structure ~current_level:0 m;
      fragments_generic m);
  check "a meet of variables bounded by legacy, generalized structurally"
    ~expected:"monadic generic, comonadic generic" (fun () ->
      let u = W.newvar 1 and v = W.newvar 1 in
      W.submode_exn u (W.of_const W.Const.legacy);
      W.submode_exn (W.of_const W.Const.legacy) v;
      let m = W.meet [u; v] in
      W.generalize_structure ~current_level:0 m;
      fragments_generic m);
  check "an instance of a join of generic variables" ~expected:"not generic"
    (fun () ->
      let m = W.join [W.newvar 1; W.newvar 1] in
      W.generalize ~current_level:0 m;
      generic
        (with_copy_scope (fun copy_scope ->
             W.instantiate ~copy_scope ~current_level:0 m)));
  check "an instance of a meet of generic variables" ~expected:"not generic"
    (fun () ->
      let m = W.meet [W.newvar 1; W.newvar 1] in
      W.generalize ~current_level:0 m;
      generic
        (with_copy_scope (fun copy_scope ->
             W.instantiate ~copy_scope ~current_level:0 m)))

let pr_regionality c = Format_doc.asprintf "%a" Regionality.Const.print c

let opt = function
  | None -> "None"
  | Some c -> Format_doc.asprintf "%a" Locality.Const.print c

let () =
  (* The precise bounds of a join are the joins of the precise bounds. *)
  check "the floor of a join of a variable above local and one above global"
    ~expected:"local" (fun () ->
      let u = W.newvar 0 and v = W.newvar 0 in
      W.submode_exn (W.of_const W.Const.legacy) v;
      W.submode_exn (W.min_with_comonadic Areality Regionality.local) u;
      let floor = W.Comonadic.Guts.get_floor (W.join [u; v]).comonadic in
      pr_regionality floor.areality);
  check
    "the ceiling of a meet of a variable below global and an unconstrained one"
    ~expected:"global" (fun () ->
      let u = W.newvar 0 and v = W.newvar 0 in
      W.submode_exn u (W.max_with_comonadic Areality Regionality.global);
      let ceil = W.Guts.get_ceil (W.meet [u; v]) in
      pr_regionality ceil.areality);
  (* [check_const_conservative] may say [None] of a constant, but never gives a
     constant for a mode that isn't one. *)
  check "check_const_conservative of a meet of two unconstrained variables"
    ~expected:"None" (fun () ->
      opt
        (Locality.Guts.check_const_conservative
           (Locality.meet [Locality.newvar 0; Locality.newvar 0])));
  (* CR-someday lwhite: [Solver.get_loose_floor] of a join joins the upper
     bounds of the variables instead of their lower bounds, so this join of two
     unconstrained variables (which could both still be global) is taken for the
     constant local. *)
  check "check_const_conservative of a join of two unconstrained variables"
    ~expected:"None" (fun () ->
      opt
        (Locality.Guts.check_const_conservative
           (Locality.join [Locality.newvar 0; Locality.newvar 0])))

let () =
  (* Getting the constant of a mode that isn't one is an internal error, whose
     message (printed on [Format.err_formatter]) gives the bounds. *)
  check "to_const_exn of a variable between global and local"
    ~expected:"Fatal_error with floor global and ceiling local" (fun () ->
      let err = Format.err_formatter in
      let saved = Format.pp_get_formatter_out_functions err () in
      let b = Buffer.create 80 in
      Format.pp_set_formatter_out_functions err
        { saved with
          out_string = (fun s pos len -> Buffer.add_substring b s pos len);
          out_flush = ignore
        };
      Fun.protect
        ~finally:(fun () -> Format.pp_set_formatter_out_functions err saved)
        (fun () ->
          match WL.to_const_exn (WL.newvar 0) with
          | _ -> "a constant"
          | exception Misc.Fatal_error ->
            let msg = Buffer.contents b in
            let has s =
              let n = String.length s in
              let rec go i =
                i + n <= String.length msg
                && (String.sub msg i n = s || go (i + 1))
              in
              go 0
            in
            if has "floor = global" && has "ceil = local"
            then "Fatal_error with floor global and ceiling local"
            else "Fatal_error: " ^ msg))

let () =
  let desc : type l r. (l * r) WL.Comonadic.t -> string =
   fun m ->
    match WL.get_comonadic_desc m with
    | Amode _ -> "a constant"
    | Amodevar _ -> "a variable"
    | Amodejoin (_, mvs) -> Printf.sprintf "a join of %d" (List.length mvs)
    | Amodemeet (_, mvs) -> Printf.sprintf "a meet of %d" (List.length mvs)
  in
  check "the description of a constant" ~expected:"a constant" (fun () ->
      desc (WL.of_const WL.Const.legacy).comonadic);
  check "the description of a meet of two variables" ~expected:"a meet of 2"
    (fun () -> desc (WL.meet [WL.newvar 0; WL.newvar 0]).comonadic);
  let equal : type l r. (l * r) WL.t -> (l * r) WL.t -> string =
   fun a b ->
    bool
      (WL.Desc.equal WL.obj_comonadic
         (WL.get_comonadic_desc a.comonadic)
         (WL.get_comonadic_desc b.comonadic))
  in
  check "descriptions of equal constants are equal" ~expected:"true" (fun () ->
      equal (WL.of_const WL.Const.legacy) (WL.of_const WL.Const.legacy));
  check "descriptions of different constants are equal" ~expected:"false"
    (fun () -> equal (WL.of_const WL.Const.legacy) (WL.of_const WL.Const.max));
  check "descriptions of a variable and of a join of it are equal"
    ~expected:"false" (fun () ->
      let u = WL.newvar 0 and v = WL.newvar 0 in
      equal (WL.disallow_right u) (WL.join [u; v]));
  check "descriptions of two joins of the same variables are equal"
    ~expected:"true" (fun () ->
      let u = WL.newvar 0 and v = WL.newvar 0 in
      equal (WL.join [u; v]) (WL.join [u; v]));
  check "descriptions of two meets of the same variables are equal"
    ~expected:"true" (fun () ->
      let u = WL.newvar 0 and v = WL.newvar 0 in
      equal (WL.meet [u; v]) (WL.meet [u; v]))
