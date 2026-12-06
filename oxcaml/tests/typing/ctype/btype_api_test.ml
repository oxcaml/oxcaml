(* Exported functions of [Btype] that the type checker doesn't call, or not in
   these states, so no source program tests them. *)

open Types

let () = ignore Printtyp.type_expr

let section name = Printf.printf "== %s\n" name

let bool b = if b then "true" else "false"

let value = Jkind.Builtin.value ~why:(Unknown "btype_api_test")

let () =
  section "TypeSet.exists";
  let a = Btype.newgenvar value and b = Btype.newgenvar value in
  let s = Btype.TypeSet.(add a (singleton b)) in
  Printf.printf "exists a in {a, b}: %s\n"
    (bool (Btype.TypeSet.exists (eq_type a) s));
  Printf.printf "exists int in {a, b}: %s\n"
    (bool (Btype.TypeSet.exists (eq_type Predef.type_int) s))

let () =
  section "TypeHash.mem";
  let a = Btype.newgenvar value and b = Btype.newgenvar value in
  let h = Btype.TypeHash.create 1 in
  Btype.TypeHash.add h a ();
  Printf.printf "a in {a}: %s\n" (bool (Btype.TypeHash.mem h a));
  Printf.printf "b in {a}: %s\n" (bool (Btype.TypeHash.mem h b))

let () =
  section "prefixed_label_name";
  List.iter
    (fun l -> Printf.printf "%S\n" (Btype.prefixed_label_name l))
    [Nolabel; Labelled "l"; Optional "o"; Position "p"]

let () =
  section "mark_type_params";
  (* It marks the sons of a node, but not the node itself. *)
  let a = Btype.newgenvar value in
  let pair = Btype.newgenty (Ttuple [None, a; None, Predef.type_int]) in
  with_type_mark (fun mark ->
      Btype.mark_type_params mark pair;
      Printf.printf "node marked: %s\n" (bool (not (not_marked_node mark pair)));
      Printf.printf "son marked: %s\n" (bool (not (not_marked_node mark a))))

let () =
  section "copy_type_desc";
  (* Type variables lose their name unless [keep_names] is set. *)
  let desc = Tvar { name = Some "a"; jkind = value } in
  let name = function
    | Tvar { name = Some n; _ } -> n
    | Tvar { name = None; _ } -> "(none)"
    | _ -> "(not a variable)"
  in
  Printf.printf "default: %s\n" (name (Btype.copy_type_desc Fun.id Fun.id desc));
  Printf.printf "keep_names: %s\n"
    (name (Btype.copy_type_desc ~keep_names:true Fun.id Fun.id desc))

let () =
  section "forget_abbrev";
  (* Removes the expansion of one path from a cache, also through links, keeping
     the other expansions. *)
  let p1 = Path.Pident (Ident.create_local "t1")
  and p2 = Path.Pident (Ident.create_local "t2") in
  let ty = Predef.type_int in
  let cached mem p =
    let rec go = function
      | Mnil -> false
      | Mcons (_, p', _, _, rem) -> Path.same p p' || go rem
      | Mlink r -> go !r
    in
    go !mem
  in
  let mem =
    ref (Mcons (Public, p1, ty, ty, Mcons (Public, p2, ty, ty, Mnil)))
  in
  Btype.forget_abbrev mem p2;
  Printf.printf "forget t2: t1 %s, t2 %s\n"
    (bool (cached mem p1))
    (bool (cached mem p2));
  let inner = ref (Mcons (Public, p1, ty, ty, Mnil)) in
  let mem = ref (Mlink inner) in
  Btype.forget_abbrev mem p1;
  Printf.printf "forget t1 through a link: t1 %s\n" (bool (cached mem p1))

module Mod_bounds = Btype.Jkind0.Mod_bounds

let () =
  section "Mod_bounds.set_min_in_set";
  let open Jkind_axis in
  let eq = Mod_bounds.equal in
  Printf.printf "all axes of max: min %s\n"
    (bool
       (eq
          (Mod_bounds.set_min_in_set Mod_bounds.max Axis_set.all)
          Mod_bounds.min));
  Printf.printf "no axes of max: max %s\n"
    (bool
       (eq
          (Mod_bounds.set_min_in_set Mod_bounds.max Axis_set.empty)
          Mod_bounds.max));
  let ext =
    Mod_bounds.set_min_in_set Mod_bounds.max
      (Axis_set.singleton (Nonmodal Externality))
  in
  Printf.printf "externality of max: externality min %s, crossing max %s\n"
    (bool (Externality.equal (Mod_bounds.externality ext) Externality.min))
    (bool
       (Mode.Crossing.equal (Mod_bounds.crossing ext)
          (Mod_bounds.crossing Mod_bounds.max)));
  let modal =
    Mod_bounds.set_min_in_set Mod_bounds.max
      (Axis_set.singleton (Modal (Comonadic Areality)))
  in
  Printf.printf "areality of max: externality max %s, crossing max %s\n"
    (bool (Externality.equal (Mod_bounds.externality modal) Externality.max))
    (bool
       (Mode.Crossing.equal
          (Mod_bounds.crossing modal)
          (Mod_bounds.crossing Mod_bounds.max)))

let () =
  section "type_iterators_without_type_expr";
  let it = Btype.type_iterators_without_type_expr in
  it.it_type_expr it Predef.type_int;
  it.it_do_type_expr it ();
  print_endline "default type_expr iterators do nothing"

let () =
  section "With_bounds.is_empty";
  let module W = Btype.Jkind0.With_bounds in
  Printf.printf "No_with_bounds: %s\n" (bool (W.is_empty No_with_bounds));
  Printf.printf "With_bounds {}: %s\n"
    (bool (W.is_empty (With_bounds With_bounds_types.empty)));
  let one =
    W.add_modality ~modality:Mode.Modality.Const.id ~type_expr:Predef.type_int
      No_with_bounds
  in
  Printf.printf "With_bounds {int}: %s\n" (bool (W.is_empty one))

let () =
  section "Jkind.Builtin";
  let print name jk =
    Format.printf "%s: %a@." name
      (Format_doc.compat (Jkind.format Env.empty))
      jk
  in
  print "scannable" (Jkind.Builtin.scannable ~why:Dummy_jkind);
  print "immediate_or_null"
    (Jkind.Builtin.immediate_or_null ~why:(Primitive (Ident.create_local "p")))

(* Ported from Leo White (AI)'s later version of this test, for code that no
   other test reaches. *)
let () =
  section "For_copy copies of modes";
  (* The copies of mode variables made in a copy scope are independent of the
     originals: fixing a copy doesn't constrain its original. *)
  let module W = Mode.With_locality in
  let was_enabled = Language_extension.(is_at_least Mode_polymorphism Alpha) in
  Language_extension.(enable Mode_polymorphism Alpha);
  let snapshot = Btype.snapshot () in
  Fun.protect ~finally:(fun () ->
      Btype.backtrack snapshot;
      if not was_enabled then Language_extension.disable Mode_polymorphism)
  @@ fun () ->
  let free m =
    match W.submode (W.of_const W.Const.max) m with
    | Ok () -> "unconstrained"
    | Error _ -> "constrained"
  in
  let fix_to_min m = W.submode_exn m (W.of_const W.Const.min) in
  let generalized () =
    let v = W.newvar 1 in
    W.generalize ~current_level:0 v;
    v
  in
  let case name v copy =
    fix_to_min (Btype.For_copy.with_scope (fun scope -> copy scope v));
    Printf.printf "%s, original: %s\n" name (free v)
  in
  case "generic copy" (generalized ()) Btype.For_copy.mode_copy_generic;
  case "copy for saving" (generalized ()) Btype.For_copy.mode_copy_for_saving;
  let saved =
    Btype.For_copy.with_scope (fun scope ->
        Btype.For_copy.mode_copy_for_saving scope (generalized ()))
  in
  case "copy for restoring" saved Btype.For_copy.mode_copy_for_restoring
