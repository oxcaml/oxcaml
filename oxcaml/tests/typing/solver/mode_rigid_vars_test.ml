(* Rigid mode variables (at [rigid_level]), which stand for any mode within
   their bounds, as the modes of a mode-polymorphic signature do when an
   implementation is checked against it: a constraint involving a rigid variable
   must hold for every mode it may stand for, and never constrains it further.
   Also the bounds that lowering the level of a variable propagates. Each line
   gives the case, the expected result and the actual result; the solver state
   and the extension are restored after each case. *)

open Mode
module R = Regionality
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

let result = function Ok () -> "ok" | Error _ -> "error"

let rigid () = R.newvar R.rigid_level

let regional = R.of_const R.Const.Regional

let pr c = Format_doc.asprintf "%a" R.Const.print c

let () =
  check "a rigid variable below itself" ~expected:"ok" (fun () ->
      let a = rigid () in
      result (R.submode a a));
  (* Either could be local while the other is global. *)
  check "a rigid variable below another" ~expected:"error" (fun () ->
      result (R.submode (rigid ()) (rigid ())));
  (* The rigid variable could be global. *)
  check "a variable above regional, below a rigid variable" ~expected:"error"
    (fun () ->
      let v = R.newvar 0 in
      R.submode_exn regional v;
      result (R.submode v (rigid ())));
  (* The rigid variable could be local. *)
  check "a rigid variable below a variable below regional" ~expected:"error"
    (fun () ->
      let u = R.newvar 0 in
      R.submode_exn u regional;
      result (R.submode (rigid ()) u));
  (* Below a rigid variable is only what is below all it may stand for. *)
  check "an unconstrained variable, after it is put below a rigid variable"
    ~expected:"global" (fun () ->
      let u = R.newvar 0 in
      ignore (R.submode u (rigid ()));
      pr (R.zap_to_ceil_exn u))

(* The solver records a constraint between two variables on one of them only, so
   a variable's own bounds may lag behind those that others give it; a rigid
   variable still can't be reached through it. *)
let () =
  (* [v] is above [w], which is raised to regional after the constraint. *)
  check "a variable above one above regional, below a rigid variable"
    ~expected:"error" (fun () ->
      let w = R.newvar 0 and v = R.newvar 0 in
      R.submode_exn w v;
      R.submode_exn regional w;
      result (R.submode v (rigid ())));
  (* [u], at a higher level, is below [x], which is lowered to global after the
     constraint. *)
  check "a rigid variable below a variable below one below global"
    ~expected:"error" (fun () ->
      let x = R.newvar 0 and u = R.newvar 1 in
      R.submode_exn u x;
      R.submode_exn x (R.of_const R.Const.Global);
      result (R.submode (rigid ()) u))

(* A generic variable [u] below variables at lower levels, instantiated as a
   rigid variable: its bounds are those the variables above it give. *)
let at_most c = W.max_with_comonadic Areality (R.of_const c)

let rigid_instance u =
  W.generalize ~current_level:1 u;
  with_copy_scope (fun copy_scope ->
      W.instantiate ~copy_scope ~current_level:W.rigid_level u)

let () =
  check
    "a rigid instance below a variable below one below regional, below regional"
    ~expected:"ok" (fun () ->
      let x = W.newvar 0 and w = W.newvar 1 and u = W.newvar 2 in
      W.submode_exn x (at_most Regional);
      W.submode_exn w x;
      W.submode_exn u w;
      result (W.submode (rigid_instance u) (at_most Regional)));
  check
    "a rigid instance below two variables below one below regional, below \
     global"
    ~expected:"error" (fun () ->
      let x = W.newvar 0 in
      let w1 = W.newvar 1 and w2 = W.newvar 1 in
      let u = W.newvar 2 in
      W.submode_exn x (at_most Regional);
      W.submode_exn w1 x;
      W.submode_exn w2 x;
      W.submode_exn u w1;
      W.submode_exn u w2;
      result (W.submode (rigid_instance u) (at_most Global)))

let () =
  (* A variable at a higher level than the variable above it doesn't follow the
     upper bounds that one gets; lowering its level does. *)
  check
    "a variable below one bounded by regional afterwards, at the latter's level"
    ~expected:"regional" (fun () ->
      let u = R.newvar 2 and v = R.newvar 1 in
      R.submode_exn u v;
      R.submode_exn v regional;
      R.update_level 1 u;
      pr (R.zap_to_ceil_exn u))
