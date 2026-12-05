(* Translation of mod bounds through [Typemode]'s interface. *)

open Mode

let print label bounds =
  let modes = Typemode.untransl_mod_bounds bounds in
  Printf.printf "%s: [%s]\n" label
    (String.concat " "
       modes)

let with_areality a =
  let (Modality.Atom (ax, v)) =
    (Atom (Comonadic Areality, Modality.Comonadic.Atom.Meet_const a)
      : Modality.atom)
  in
  let modality = Modality.Const.set ax v Modality.Const.id in
  Typemode.Jkind.Mod_bounds.set_crossing
    (Crossing.modality modality Crossing.max)
    Typemode.Jkind.Mod_bounds.max

let () =
  (* No modifiers: the bounds are the maximal ones. *)
  let bounds, (nullability, separability) =
    Typemode.transl_mod_bounds ~warn:true []
  in
  print "no modifiers" bounds;
  Printf.printf "no modifiers is max: %b, no nullability: %b, \
                 no separability: %b\n"
    (Typemode.Jkind.Mod_bounds.is_max bounds)
    (Option.is_none nullability) (Option.is_none separability);
  (* Closing bounds under implied modalities: [global] implies [aliased],
     [forkable] and [unyielding] (which are then not printed), while
     [regional] implies nothing. *)
  print "global" (with_areality Regionality.Const.Global);
  print "closed global"
    (Typemode.close_implied_mod_bounds
       (with_areality Regionality.Const.Global));
  print "regional" (with_areality Regionality.Const.Regional);
  print "closed regional"
    (Typemode.close_implied_mod_bounds
       (with_areality Regionality.Const.Regional))
