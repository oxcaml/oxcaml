(* The solver functions on mode variables of [Mode]'s interface that the type
   checker uses little or not at all: zapping, constancy, equations, printing
   and levels. They are tested on one comonadic axis (regionality), one monadic
   axis (contention, whose order is the opposite of the solver's), and the
   products of both kinds. Each case is labelled with the reason for its
   expected result. The solver state is restored after each case. *)

open Mode

let probe f =
  let s = Btype.snapshot () in
  Fun.protect ~finally:(fun () -> Btype.backtrack s) f

let case name f = Printf.printf "%s: %s\n" name (probe f)

(* Without the mode polymorphism extension, new variables are all at level 0,
   and so aren't generic. *)
let with_mode_polymorphism f =
  let was_enabled = Language_extension.(is_at_least Mode_polymorphism Alpha) in
  Language_extension.(enable Mode_polymorphism Alpha);
  Fun.protect f ~finally:(fun () ->
      if not was_enabled then Language_extension.disable Mode_polymorphism)

let poly_case name f = case name (fun () -> with_mode_polymorphism f)

let raises f = match f () with _ -> "returns" | exception _ -> "raises"

let pp : Hint.pinpoint = Location.none, Expression

(* The error of a failed [equate_err], as the type checker would report it. *)
let report f =
  match f () with
  | () -> "ok"
  | exception e -> (
    match Location.error_of_exn e with
    | Some (`Ok err) ->
      String.concat " "
        (List.filter_map
           (fun l -> match String.trim l with "" -> None | l -> Some l)
           (String.split_on_char '\n'
              (Format.asprintf "%a" Location.print_report err)))
    | _ -> raise e)

module type Axis = sig
  include Mode_intf.Common

  val of_const : Const.t -> ('l * 'r) t

  val name : string

  (* Constants with [lo < hi]. *)
  val lo : Const.t

  val hi : Const.t
end

module Test (A : Axis) = struct
  let pc c = Format_doc.asprintf "%a" A.Const.print c

  let opt = function None -> "None" | Some c -> "Some " ^ pc c

  (* A variable with bounds [lo] and [hi]. *)
  let between () =
    let v = A.newvar 0 in
    A.submode_exn (A.of_const A.lo) v;
    A.submode_exn v (A.of_const A.hi);
    v

  let run () =
    let c = A.name ^ ": " in
    let lo = pc A.lo and hi = pc A.hi in
    case
      (c ^ "zap_to_floor of a variable in [lo, hi] is Some lo (" ^ lo ^ ")")
      (fun () -> opt (A.zap_to_floor (between ())));
    case
      (c ^ "zap_to_ceil of a variable in [lo, hi] is Some hi (" ^ hi ^ ")")
      (fun () -> opt (A.zap_to_ceil (between ())));
    case
      (c ^ "zap_to_floor_exn of a variable in [lo, hi] is lo (" ^ lo ^ ")")
      (fun () -> pc (A.zap_to_floor_exn (between ())));
    case
      (c ^ "zap_to_ceil_exn of a variable in [lo, hi] is hi (" ^ hi ^ ")")
      (fun () -> pc (A.zap_to_ceil_exn (between ())));
    case (c ^ "zapping fixes the variable: hi is no longer above it") (fun () ->
        let v = between () in
        ignore (A.zap_to_floor_exn v);
        match A.submode (A.of_const A.hi) v with
        | Ok () -> "hi is below"
        | Error _ -> "hi is not below");
    poly_case (c ^ "zap_to_floor of a generic variable is None") (fun () ->
        opt (A.zap_to_floor (A.newvar A.generic_level)));
    poly_case (c ^ "zap_to_ceil of a generic variable is None") (fun () ->
        opt (A.zap_to_ceil (A.newvar A.generic_level)));
    poly_case (c ^ "zap_to_floor_exn of a generic variable raises") (fun () ->
        raises (fun () -> A.zap_to_floor_exn (A.newvar A.generic_level)));
    poly_case (c ^ "zap_to_ceil_exn of a generic variable raises") (fun () ->
        raises (fun () -> A.zap_to_ceil_exn (A.newvar A.generic_level)));
    poly_case (c ^ "check_generic of a generic variable is true") (fun () ->
        string_of_bool (A.check_generic (A.newvar A.generic_level)));
    poly_case
      (c
     ^ "check_const_or_level_0 of a constant, and of variables at levels 0 and \
        1 are true, true, false") (fun () ->
        String.concat ", "
          (List.map string_of_bool
             [ A.check_const_or_level_0 (A.of_const A.lo);
               A.check_const_or_level_0 (A.newvar 0);
               A.check_const_or_level_0 (A.newvar 1) ]));
    case
      (c
     ^ "equate_exn of a variable in [lo, hi] and lo succeeds, fixing it to lo")
      (fun () ->
        let v = between () in
        A.equate_exn v (A.of_const A.lo);
        pc (A.zap_to_ceil_exn v));
    case (c ^ "equate_exn of lo and hi raises") (fun () ->
        raises (fun () -> A.equate_exn (A.of_const A.lo) (A.of_const A.hi)));
    case (c ^ "equate_err of lo and hi reports lo is not hi") (fun () ->
        report (fun () -> A.equate_err pp (A.of_const A.lo) (A.of_const A.hi)));
    case (c ^ "print of a constant prints it") (fun () ->
        Format_doc.asprintf "%a" (A.print ()) (A.of_const A.hi))
end

module Regionality_test = Test (struct
  include Regionality

  let of_const c = of_const c

  let name = "regionality"

  let lo = Regionality.Const.Global

  let hi = Regionality.Const.Local
end)

module Contention_test = Test (struct
  include Contention

  let of_const c = of_const c

  let name = "contention"

  let lo = Contention.Const.Uncontended

  let hi = Contention.Const.Contended
end)

module Comonadic_test = Test (struct
  include With_regionality.Comonadic

  let of_const c = of_const c

  let name = "comonadic product"

  let lo = With_regionality.Comonadic.Const.min

  let hi = With_regionality.Comonadic.Const.max
end)

module Monadic_test = Test (struct
  include With_regionality.Monadic

  let of_const c = of_const c

  let name = "monadic product"

  let lo = With_regionality.Monadic.Const.min

  let hi = With_regionality.Monadic.Const.max
end)

module Product_test = Test (struct
  include With_regionality

  let of_const c = of_const c

  let name = "product"

  let lo = With_regionality.Const.min

  let hi = With_regionality.Const.max
end)

let () =
  Regionality_test.run ();
  Contention_test.run ();
  Comonadic_test.run ();
  Monadic_test.run ();
  Product_test.run ()
