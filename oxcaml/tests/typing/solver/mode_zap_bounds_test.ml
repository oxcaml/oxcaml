(* Zap scopes ([With_regionality.with_zap_scope]) with generic modes that are
   partly constant: fixed to the minimum, or with a constant fragment. Each line
   gives the case, the expected result and the actual result; the solver state
   and the extension are restored after each case. *)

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

let () =
  (* [u] is below and above the generic mode [g] on the areality axis, which
     zaps it to legacy; but with [g] fixed to the minimum, [u] must be global
     anyway. *)
  check "a variable around a generic mode fixed to the minimum"
    ~expected:"global" (fun () ->
      let u = Regionality.newvar 0 in
      let g = W.newvar W.generic_level in
      W.with_zap_scope (fun ~zap_scope ->
          W.submode_exn (W.min_with_comonadic Areality u) g;
          W.submode_exn g (W.max_with_comonadic Areality u);
          W.submode_exn g (W.of_const W.Const.min);
          W.add_mode_to_zap_scope ~arg:false g zap_scope);
      Format_doc.asprintf "%a" Regionality.Const.print
        (Regionality.zap_to_floor_exn u));
  (* A generic mode whose monadic fragment is constant: only the comonadic
     variable below it is zapped, to its floor. *)
  check "a variable below a generic mode with a constant monadic fragment"
    ~expected:"global" (fun () ->
      let u = Regionality.newvar 0 in
      let v = W.newvar W.generic_level in
      let g : _ W.t =
        { monadic = W.Monadic.of_const W.Monadic.Const.legacy;
          comonadic = v.comonadic
        }
      in
      W.with_zap_scope (fun ~zap_scope ->
          W.submode_exn (W.min_with_comonadic Areality u) g;
          W.add_mode_to_zap_scope ~arg:false g zap_scope);
      (* Zapped to global, [u] can't be local any more. *)
      match Regionality.submode (Regionality.of_const Local) u with
      | Ok () -> "local"
      | Error _ -> "global")
