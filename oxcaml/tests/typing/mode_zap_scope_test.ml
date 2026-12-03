(* Zap scopes ([With_regionality.with_zap_scope]): when the scope is resolved,
   the variables that bound a generic mode registered in it are zapped: to their
   floor if they are only below it, to their ceiling if only above, and to
   legacy if both. Here the variables are on single axes, bounding the generic
   mode through [min_with_*] and [max_with_*] (which set one axis and leave the
   others at the bottom or top). Each line gives the case, the expected value of
   the variable after the scope is resolved, and the actual value. *)

open Mode
module W = With_regionality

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

(* A comonadic axis [ax] with the variable [u] below the generic mode if
   [below], and above it if [above]. *)
let comonadic (type a) (ax : a W.Comonadic.Axis.t) (u : (a, _) mode)
    ~(print : a -> string) ~below ~above =
  let g = W.newvar W.generic_level in
  W.with_zap_scope (fun ~zap_scope ->
      if below then W.submode_exn (W.min_with_comonadic ax u) g;
      if above then W.submode_exn g (W.max_with_comonadic ax u);
      W.add_mode_to_zap_scope ~arg:false g zap_scope);
  print (W.Comonadic.Per_axis.zap_to_floor ax u)

let monadic (type a) (ax : a W.Monadic.Axis.t) (u : (a, _) mode)
    ~(print : a -> string) ~below ~above =
  let g = W.newvar W.generic_level in
  W.with_zap_scope (fun ~zap_scope ->
      if below then W.submode_exn (W.min_with_monadic ax u) g;
      if above then W.submode_exn g (W.max_with_monadic ax u);
      W.add_mode_to_zap_scope ~arg:false g zap_scope);
  print (W.Monadic.Per_axis.zap_to_floor ax u)

let str pp x = Format_doc.asprintf "%a" pp x

let () =
  let both = comonadic ~below:true ~above:true in
  check "regionality, both" ~expected:"global" (fun () ->
      both Areality (Regionality.newvar 0) ~print:(str Regionality.Const.print));
  check "linearity, both" ~expected:"many" (fun () ->
      both Linearity (Linearity.newvar 0) ~print:(str Linearity.Const.print));
  check "portability, both" ~expected:"nonportable" (fun () ->
      both Portability (Portability.newvar 0)
        ~print:(str Portability.Const.print));
  check "forkable, both" ~expected:"forkable" (fun () ->
      both Forkable (Forkable.newvar 0) ~print:(str Forkable.Const.print));
  check "yielding, both" ~expected:"unyielding" (fun () ->
      both Yielding (Yielding.newvar 0) ~print:(str Yielding.Const.print));
  check "statefulness, both" ~expected:"stateful" (fun () ->
      both Statefulness (Statefulness.newvar 0)
        ~print:(str Statefulness.Const.print));
  let both = monadic ~below:true ~above:true in
  check "uniqueness, both" ~expected:"aliased" (fun () ->
      both Uniqueness (Uniqueness.newvar 0) ~print:(str Uniqueness.Const.print));
  check "contention, both" ~expected:"uncontended" (fun () ->
      both Contention (Contention.newvar 0) ~print:(str Contention.Const.print));
  check "visibility, both" ~expected:"read_write" (fun () ->
      both Visibility (Visibility.newvar 0) ~print:(str Visibility.Const.print));
  check "staticity, both" ~expected:"dynamic" (fun () ->
      both Staticity (Staticity.newvar 0) ~print:(str Staticity.Const.print));
  (* Only below: the floor; only above: the ceiling. *)
  check "linearity, below" ~expected:"many" (fun () ->
      comonadic ~below:true ~above:false Linearity (Linearity.newvar 0)
        ~print:(str Linearity.Const.print));
  check "linearity, above" ~expected:"once" (fun () ->
      comonadic ~below:false ~above:true Linearity (Linearity.newvar 0)
        ~print:(str Linearity.Const.print));
  check "contention, below" ~expected:"uncontended" (fun () ->
      monadic ~below:true ~above:false Contention (Contention.newvar 0)
        ~print:(str Contention.Const.print));
  check "contention, above" ~expected:"contended" (fun () ->
      monadic ~below:false ~above:true Contention (Contention.newvar 0)
        ~print:(str Contention.Const.print))

(* The same with two generic modes: the variable is above the one registered
   last (and so considered first), and below the other. *)
let () =
  check "regionality, above one and below another" ~expected:"global" (fun () ->
      let u = Regionality.newvar 0 in
      let g1 = W.newvar W.generic_level and g2 = W.newvar W.generic_level in
      W.with_zap_scope (fun ~zap_scope ->
          W.submode_exn (W.min_with_comonadic Areality u) g1;
          W.submode_exn g2 (W.max_with_comonadic Areality u);
          W.add_mode_to_zap_scope ~arg:false g1 zap_scope;
          W.add_mode_to_zap_scope ~arg:false g2 zap_scope);
      str Regionality.Const.print (W.Comonadic.Per_axis.zap_to_floor Areality u));
  (* A comonadic variable below the comonadic fragment of a generic mode, and,
     through [comonadic_to_monadic_min], below the monadic fragment of another:
     it is only below, and so zapped to its floor. *)
  check "comonadic fragment, below both fragments"
    ~expected:"global,many,portable,forkable,unyielding,stateless" (fun () ->
      let c = W.Comonadic.newvar 0 in
      let g1 = W.newvar W.generic_level and g2 = W.newvar W.generic_level in
      W.with_zap_scope (fun ~zap_scope ->
          W.submode_exn { (W.of_const W.Const.min) with comonadic = c } g1;
          W.submode_exn
            { comonadic = W.Comonadic.of_const W.Comonadic.Const.min;
              monadic = W.comonadic_to_monadic_min c
            }
            g2;
          W.add_mode_to_zap_scope ~arg:false g2 zap_scope;
          W.add_mode_to_zap_scope ~arg:false g1 zap_scope);
      str W.Comonadic.Const.print (W.Comonadic.zap_to_floor_exn c))
