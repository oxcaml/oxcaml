(* More solver functions of [Mode]'s interface that the type checker uses little
   or not at all, on the products of modes and on locality: errors, constancy
   checks, joins with constants and zapping to legacy. Each line gives the case,
   the expected result (with the reason when it isn't obvious) and the actual
   result. The solver state is restored after each case. *)

[@@@ocaml.warning "-18"]

open Mode
module W = With_regionality

let check name ~expected f =
  let s = Btype.snapshot () in
  let actual = Fun.protect ~finally:(fun () -> Btype.backtrack s) f in
  Printf.printf "%s: expected %s, got %s\n" name expected actual

let with_mode_polymorphism f =
  let was_enabled = Language_extension.(is_at_least Mode_polymorphism Alpha) in
  Language_extension.(enable Mode_polymorphism Alpha);
  Fun.protect f ~finally:(fun () ->
      if not was_enabled then Language_extension.disable Mode_polymorphism)

let raises f = match f () with _ -> "returns" | exception _ -> "raises"

let pc = Format_doc.asprintf "%a" W.Const.print

let pp : Hint.pinpoint = Location.none, Expression

let local = { W.Const.legacy with areality = Regionality.Const.Local }

let print_error ({ left; right } : Mode_intf.print_error) =
  let pr p = Format_doc.asprintf "%t" (fun ppf -> ignore (p ppf)) in
  pr left ^ " vs " ^ pr right

let () =
  check "to_simple_error of local <= legacy"
    ~expected:"locality: local vs global" (fun () ->
      match W.submode (W.of_const local) (W.of_const W.Const.legacy) with
      | Ok () -> "ok"
      | Error e ->
        let (W.Error (ax, { left; right })) = W.to_simple_error e in
        Format_doc.asprintf "%a: %a vs %a" W.Axis.print ax
          (W.Const.print_axis ax) left (W.Const.print_axis ax) right);
  check "to_simple_error of contended <= legacy"
    ~expected:"contention: contended vs uncontended" (fun () ->
      let contended =
        { W.Const.legacy with contention = Contention.Const.Contended }
      in
      match W.submode (W.of_const contended) (W.of_const W.Const.legacy) with
      | Ok () -> "ok"
      | Error e ->
        let (W.Error (ax, { left; right })) = W.to_simple_error e in
        Format_doc.asprintf "%a: %a vs %a" W.Axis.print ax
          (W.Const.print_axis ax) left (W.Const.print_axis ax) right);
  check "to_simple_error of local <= global on regionality"
    ~expected:"local vs global" (fun () ->
      match Regionality.submode Regionality.local Regionality.global with
      | Ok () -> "ok"
      | Error e ->
        let { Mode_intf.left; right } = Regionality.to_simple_error e in
        Format_doc.asprintf "%a vs %a" Regionality.Const.print left
          Regionality.Const.print right);
  check "print_error of local <= global on regionality"
    ~expected:"local vs global" (fun () ->
      match Regionality.submode Regionality.local Regionality.global with
      | Ok () -> "ok"
      | Error e -> print_error (Regionality.print_error pp e));
  (* For a monadic axis, [left] and [right] are in the user's order. *)
  check "to_simple_error of contended <= uncontended on contention"
    ~expected:"contended vs uncontended" (fun () ->
      match
        Contention.submode
          (Contention.of_const Contended)
          (Contention.of_const Uncontended)
      with
      | Ok () -> "ok"
      | Error e ->
        let { Mode_intf.left; right } = Contention.to_simple_error e in
        Format_doc.asprintf "%a vs %a" Contention.Const.print left
          Contention.Const.print right);
  check "print_error of contended <= uncontended on contention"
    ~expected:"contended vs uncontended" (fun () ->
      match
        Contention.submode
          (Contention.of_const Contended)
          (Contention.of_const Uncontended)
      with
      | Ok () -> "ok"
      | Error e -> print_error (Contention.print_error pp e));
  check "equate_err of two equal constants on each kind of mode"
    ~expected:"returns, returns, returns, returns" (fun () ->
      String.concat ", "
        [ raises (fun () ->
              Regionality.equate_err pp Regionality.local Regionality.local);
          raises (fun () ->
              Contention.equate_err pp
                (Contention.of_const Shared)
                (Contention.of_const Shared));
          raises (fun () ->
              W.Comonadic.equate_err pp
                (W.Comonadic.of_const W.Comonadic.Const.max)
                (W.Comonadic.of_const W.Comonadic.Const.max));
          raises (fun () ->
              W.Monadic.equate_err pp
                (W.Monadic.of_const W.Monadic.Const.max)
                (W.Monadic.of_const W.Monadic.Const.max)) ]);
  check "submode_exn of local <= legacy raises" ~expected:"raises" (fun () ->
      raises (fun () ->
          W.submode_exn (W.of_const local) (W.of_const W.Const.legacy)));
  check "to_const_exn of a constant" ~expected:(pc local) (fun () ->
      pc (W.to_const_exn (W.of_const local)));
  check "to_const_exn of a generic variable raises" ~expected:"raises"
    (fun () ->
      with_mode_polymorphism (fun () ->
          raises (fun () -> W.to_const_exn (W.newvar W.generic_level))));
  check "zap_to_legacy_exn of a generic variable raises" ~expected:"raises"
    (fun () ->
      with_mode_polymorphism (fun () ->
          raises (fun () ->
              W.zap_to_legacy_exn ~arg:false (W.newvar W.generic_level))));
  (* Without committing, zapping doesn't constrain the variable, which can still
     be local afterwards. *)
  check "zap_to_legacy_force without commit, then local <= the variable"
    ~expected:"legacy, ok" (fun () ->
      let v = W.newvar 0 in
      let c = W.zap_to_legacy_force ~commit:false ~arg:false v in
      (if W.Const.equal c W.Const.legacy then "legacy" else pc c)
      ^ ", "
      ^
      match W.submode (W.of_const local) v with
      | Ok () -> "ok"
      | Error _ -> "error");
  check "Guts.check_const of a constant and of a variable"
    ~expected:(pc local ^ ", None")
    (fun () ->
      let opt = function None -> "None" | Some c -> pc c in
      opt (W.Guts.check_const (W.of_const local))
      ^ ", "
      ^ opt (W.Guts.check_const (W.newvar 0)));
  (* The checks look at both fragments. *)
  check "Guts.check_const of constant monadic and variable comonadic fragments"
    ~expected:"None" (fun () ->
      let m : W.lr =
        { (W.of_const W.Const.legacy) with comonadic = W.Comonadic.newvar 0 }
      in
      match W.Guts.check_const m with None -> "None" | Some c -> pc c);
  check
    "to_const_exn of a constant comonadic and a generic monadic fragment raises"
    ~expected:"raises" (fun () ->
      with_mode_polymorphism (fun () ->
          let m : W.lr =
            { (W.of_const W.Const.legacy) with
              monadic = W.Monadic.newvar W.generic_level
            }
          in
          raises (fun () -> W.to_const_exn m)));
  check "join_const_with contended of the legacy mode is contended"
    ~expected:"contended" (fun () ->
      let m =
        W.join_const_with Contention Contention.Const.Contended
          (W.of_const W.Const.legacy)
      in
      Format_doc.asprintf "%a" Contention.Const.print
        (W.zap_to_ceil_exn m).contention);
  check "join_const of the monadic maximum is the monadic maximum"
    ~expected:"aliased,contended,immutable,dynamic" (fun () ->
      let m = W.join_const W.Monadic.Const.max (W.of_const W.Const.legacy) in
      Format_doc.asprintf "%a" W.Monadic.Const.print
        (W.Const.split (W.zap_to_ceil_exn m)).monadic)

(* [Guts.check_const] of a variable monadic fragment: [None] until the variable
   is fixed. *)
let () =
  let with_monadic m : W.lr =
    { (W.of_const W.Const.legacy) with monadic = m }
  in
  check "Guts.check_const of constant comonadic and variable monadic fragments"
    ~expected:"None" (fun () ->
      match W.Guts.check_const (with_monadic (W.Monadic.newvar 0)) with
      | None -> "None"
      | Some c -> pc c);
  check
    "Guts.check_const of constant comonadic and fixed variable monadic \
     fragments"
    ~expected:(pc W.Const.legacy) (fun () ->
      let v = W.Monadic.newvar 0 in
      W.Monadic.equate_exn v (W.Monadic.of_const W.Monadic.Const.legacy);
      match W.Guts.check_const (with_monadic v) with
      | None -> "None"
      | Some c -> pc c)

(* [Guts.in_bounds c m]: a variable fixed to regional and shared only has that
   constant in its bounds; moving either axis (a comonadic and a monadic one) up
   or down leaves them. *)
let () =
  let c0 =
    { W.Const.legacy with
      areality = Regionality.Const.Regional;
      contention = Contention.Const.Shared
    }
  in
  let in_bounds name c =
    check
      ("Guts.in_bounds of " ^ name ^ " in a variable fixed to " ^ pc c0)
      ~expected:(string_of_bool (c = c0))
      (fun () ->
        let v = W.newvar 0 in
        W.equate_exn v (W.of_const c0);
        string_of_bool (W.Guts.in_bounds c v))
  in
  in_bounds "itself" c0;
  in_bounds "global" { c0 with areality = Regionality.Const.Global };
  in_bounds "local" { c0 with areality = Regionality.Const.Local };
  in_bounds "uncontended" { c0 with contention = Contention.Const.Uncontended };
  in_bounds "contended" { c0 with contention = Contention.Const.Contended }

(* A variable whose regionality is between global and local, and contention
   between uncontended and contended, has all of them in its bounds. *)
let () =
  let lo =
    { W.Const.legacy with
      areality = Regionality.Const.Global;
      contention = Contention.Const.Uncontended
    }
  and hi =
    { W.Const.legacy with
      areality = Regionality.Const.Local;
      contention = Contention.Const.Contended
    }
  in
  let in_bounds name c =
    check
      ("Guts.in_bounds of " ^ name ^ " in a variable between " ^ pc lo ^ " and "
     ^ pc hi)
      ~expected:"true"
      (fun () ->
        let v = W.newvar 0 in
        W.submode_exn (W.of_const lo) v;
        W.submode_exn v (W.of_const hi);
        string_of_bool (W.Guts.in_bounds c v))
  in
  in_bounds "the lower bound" lo;
  in_bounds "the upper bound" hi;
  in_bounds "regional and shared"
    { lo with
      areality = Regionality.Const.Regional;
      contention = Contention.Const.Shared
    }

(* [Locality.Guts]: a variable between global and local isn't constant, one
   equal to global is. The conservative check only looks at the variable's own
   bounds. *)
let () =
  let opt = function
    | None -> "None"
    | Some c -> Format_doc.asprintf "%a" Locality.Const.print c
  in
  check "Locality.Guts.check_const of global" ~expected:"global" (fun () ->
      opt (Locality.Guts.check_const Locality.global));
  check "Locality.Guts.check_const_conservative of a variable and of global"
    ~expected:"None, global" (fun () ->
      opt (Locality.Guts.check_const_conservative (Locality.newvar 0))
      ^ ", "
      ^ opt (Locality.Guts.check_const_conservative Locality.global))

(* [close_over]: the comonadic mode of a closure over a value is bounded by the
   monadic mode of the value. A many (resp. portable, stateless) closure can
   only use what it closes over as aliased (resp. contended, immutable), so
   requiring that of the closure gives the value's monadic mode a lower bound in
   the user's order (a floor in the solver's). *)
let () =
  let closure () =
    let v = W.newvar 0 in
    ( v,
      W.close_over
        { monadic = W.Monadic.disallow_left v.monadic;
          comonadic = W.Comonadic.disallow_right v.comonadic
        } )
  in
  check "without constraints on the closure, the value's floor is unique"
    ~expected:"unique" (fun () ->
      let v, _ = closure () in
      Format_doc.asprintf "%a" Uniqueness.Const.print
        (W.Monadic.Per_axis.zap_to_floor Uniqueness
           (W.proj_monadic Uniqueness v)));
  check "the value under a many closure is aliased" ~expected:"aliased"
    (fun () ->
      let v, c = closure () in
      Linearity.submode_exn (W.proj_comonadic Linearity c) Linearity.many;
      Format_doc.asprintf "%a" Uniqueness.Const.print
        (W.Monadic.Per_axis.zap_to_floor Uniqueness
           (W.proj_monadic Uniqueness v)));
  check "the value under a portable closure is contended" ~expected:"contended"
    (fun () ->
      let v, c = closure () in
      Portability.submode_exn
        (W.proj_comonadic Portability c)
        (Portability.of_const Portable);
      Format_doc.asprintf "%a" Contention.Const.print
        (W.Monadic.Per_axis.zap_to_floor Contention
           (W.proj_monadic Contention v)));
  check "the value under a stateless closure is immutable" ~expected:"immutable"
    (fun () ->
      let v, c = closure () in
      Statefulness.submode_exn
        (W.proj_comonadic Statefulness c)
        (Statefulness.of_const Stateless);
      Format_doc.asprintf "%a" Visibility.Const.print
        (W.Monadic.Per_axis.zap_to_floor Visibility
           (W.proj_monadic Visibility v)))

(* [newvar_above m] (resp. [newvar_below m]) says whether it created a variable,
   which it doesn't for [max] (resp. [min]): it does if it did for either
   fragment. *)
let () =
  let mixed ~comonadic ~monadic =
    W.of_const (W.Const.merge { comonadic; monadic })
  in
  let above name m =
    check ("newvar_above " ^ name)
      ~expected:(string_of_bool (name <> "max"))
      (fun () -> string_of_bool (snd (W.newvar_above 0 m)))
  in
  let below name m =
    check ("newvar_below " ^ name)
      ~expected:(string_of_bool (name <> "min"))
      (fun () -> string_of_bool (snd (W.newvar_below 0 m)))
  in
  above "max" (W.of_const W.Const.max);
  above "max comonadic, min monadic"
    (mixed ~comonadic:W.Comonadic.Const.max ~monadic:W.Monadic.Const.min);
  above "min comonadic, max monadic"
    (mixed ~comonadic:W.Comonadic.Const.min ~monadic:W.Monadic.Const.max);
  below "min" (W.of_const W.Const.min);
  below "min comonadic, max monadic"
    (mixed ~comonadic:W.Comonadic.Const.min ~monadic:W.Monadic.Const.max);
  below "max comonadic, min monadic"
    (mixed ~comonadic:W.Comonadic.Const.max ~monadic:W.Monadic.Const.min)
