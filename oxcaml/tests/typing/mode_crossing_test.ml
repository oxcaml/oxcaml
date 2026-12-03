(* Operations on mode crossings of [Mode.Crossing] that the type checker uses
   little or not at all. A crossing is ordered like the modalities that cause
   it: the more a type crosses, the lower its crossing is (see
   [Crossing.to_modality]), so [max] crosses nothing and [min] crosses
   everything. Each line gives the case, the expected result (with the reason
   when it isn't obvious) and the actual result. *)

open Mode
module X = Crossing

let check name ~expected actual =
  Printf.printf "%s: expected %s, got %s\n" name expected actual

let b = string_of_bool

let px x = Format_doc.asprintf "%a" X.print x

(* In a box, to avoid the newlines (see below). *)
let pxb x = Format_doc.asprintf "@[<h>%a@]" X.print x

let none =
  X.create ~regionality:false ~linearity:false ~uniqueness:false
    ~portability:false ~contention:false ~forkable:false ~yielding:false
    ~statefulness:false ~visibility:false ~staticity:false

let portable_contended : X.t =
  { monadic =
      (X.create ~regionality:false ~linearity:false ~uniqueness:false
         ~portability:false ~contention:true ~forkable:false ~yielding:false
         ~statefulness:false ~visibility:false ~staticity:false)
        .monadic;
    comonadic =
      (X.create ~regionality:false ~linearity:false ~uniqueness:false
         ~portability:true ~contention:false ~forkable:false ~yielding:false
         ~statefulness:false ~visibility:false ~staticity:false)
        .comonadic
  }

let is_eq : type a b. (a, b) Misc.is_eq -> bool = function
  | Misc.Is_eq -> true
  | Misc.Is_not_eq -> false

let () =
  check "equal of no crossing and max" ~expected:"true" (b (X.equal none X.max));
  check "equal of no crossing and min" ~expected:"false"
    (b (X.equal none X.min));
  check "equal of the monadic and comonadic fragments with themselves"
    ~expected:"true, true"
    (b (X.Monadic.equal portable_contended.monadic portable_contended.monadic)
    ^ ", "
    ^ b
        (X.Comonadic.equal portable_contended.comonadic
           portable_contended.comonadic));
  (* CR-someday lwhite: [Crossing.print] separates the axes with break hints
     outside any box, which come out as newlines here (and in error messages,
     see typing-layouts/with_bounds_printing.ml). *)
  check "print of crossing portability and contention"
    ~expected:"portable contended" (px portable_contended);
  (* The join crosses what both cross, the meet what either crosses. *)
  let portable =
    X.create ~regionality:false ~linearity:false ~uniqueness:false
      ~portability:true ~contention:false ~forkable:false ~yielding:false
      ~statefulness:false ~visibility:false ~staticity:false
  in
  check "join of portable and contended+portable" ~expected:"portable"
    (pxb (X.join portable portable_contended));
  check "meet of no crossing and contended+portable"
    ~expected:"portable contended"
    (pxb (X.meet none portable_contended))

(* Crossings per axis. *)
let () =
  let co = X.Axis.Comonadic Portability and mo = X.Axis.Monadic Contention in
  let pco a = Format_doc.asprintf "%a" (X.Per_axis.print co) a in
  let pmo a = Format_doc.asprintf "%a" (X.Per_axis.print mo) a in
  let full_co = X.proj co X.min and no_co = X.proj co X.max in
  let full_mo = X.proj mo X.min and no_mo = X.proj mo X.max in
  check "per-axis equal of full and no portability crossing" ~expected:"false"
    (b (X.Per_axis.equal co full_co no_co));
  check "per-axis equal of full and full contention crossing" ~expected:"true"
    (b (X.Per_axis.equal mo full_mo full_mo));
  check "per-axis join of full and no portability crossing is no crossing"
    ~expected:(pco no_co)
    (pco (X.Per_axis.join co full_co no_co));
  check "per-axis meet of full and no portability crossing is full crossing"
    ~expected:(pco full_co)
    (pco (X.Per_axis.meet co full_co no_co));
  check "per-axis join of full and no contention crossing is no crossing"
    ~expected:(pmo no_mo)
    (pmo (X.Per_axis.join mo full_mo no_mo));
  check "per-axis meet of full and no contention crossing is full crossing"
    ~expected:(pmo full_mo)
    (pmo (X.Per_axis.meet mo full_mo no_mo));
  check "compare_obj and equal_obj of an axis with itself" ~expected:"0, true"
    (string_of_int (X.Per_axis.compare_obj co co)
    ^ ", "
    ^ b (is_eq (X.Per_axis.equal_obj co co)));
  check
    "compare_obj of a monadic and a comonadic axis, both ways, have opposite \
     signs"
    ~expected:"true"
    (b
       (Int.compare (X.Per_axis.compare_obj mo co) 0
        = -Int.compare (X.Per_axis.compare_obj co mo) 0
       && X.Per_axis.compare_obj mo co <> 0));
  check "compare_obj of two monadic axes, both ways, have opposite signs"
    ~expected:"true"
    (let mo' = X.Axis.Monadic Visibility in
     b
       (Int.compare (X.Per_axis.compare_obj mo mo') 0
        = -Int.compare (X.Per_axis.compare_obj mo' mo) 0
       && X.Per_axis.compare_obj mo mo' <> 0));
  check "equal_obj of a monadic and a comonadic axis, two monadic axes"
    ~expected:"false, false"
    (b (is_eq (X.Per_axis.equal_obj mo co))
    ^ ", "
    ^ b (is_eq (X.Per_axis.equal_obj mo (X.Axis.Monadic Visibility))));
  check "equal_obj of a monadic axis with itself, two comonadic axes"
    ~expected:"true, false"
    (b (is_eq (X.Per_axis.equal_obj mo mo))
    ^ ", "
    ^ b (is_eq (X.Per_axis.equal_obj co (X.Axis.Comonadic Linearity))));
  check "print_obj of portability and contention"
    ~expected:"portability, contention"
    (Format_doc.asprintf "%a, %a" X.Per_axis.print_obj co X.Per_axis.print_obj
       mo)

(* Applying a crossing to the legacy [With_locality] mode on both sides:
   crossing portability makes the (left) comonadic part portable instead of
   nonportable, and crossing contention makes the (right) monadic part contended
   instead of uncontended. *)
let () =
  let s = Btype.snapshot () in
  let m = With_locality.of_const With_locality.Const.legacy in
  let crossed =
    X.apply_left_right_with_locality portable_contended
      { monadic = With_locality.Monadic.disallow_left m.monadic;
        comonadic = With_locality.Comonadic.disallow_right m.comonadic
      }
  in
  let co = With_locality.Comonadic.zap_to_floor_exn crossed.comonadic in
  let mo = With_locality.Monadic.zap_to_ceil_exn crossed.monadic in
  check "portability of the crossed comonadic part" ~expected:"portable"
    (Format_doc.asprintf "%a" Portability.Const.print co.portability);
  check "contention of the crossed monadic part" ~expected:"contended"
    (Format_doc.asprintf "%a" Contention.Const.print mo.contention);
  Btype.backtrack s
