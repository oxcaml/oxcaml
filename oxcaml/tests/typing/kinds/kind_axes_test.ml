(* The axes of kinds, through the interfaces of [Jkind_axis] and [Axis_lattice]:
   the order of the non-modal axes, the per-axis operations on the non-modal
   axis, sets of axes, and the packed lattice of all axes. *)

open Jkind_axis

let section name = Printf.printf "== %s\n" name

let le_result : Misc.Le_result.t -> string = function
  | Equal -> "equal"
  | Less -> "less"
  | Not_le -> "not below"

let doc pp x = Format_doc.asprintf "%a" pp x

let () =
  section "orders of the non-modal axes";
  let externality a b =
    Printf.printf "%s <= %s: %s\n" (Externality.to_string a)
      (Externality.to_string b)
      (le_result (Externality.less_or_equal a b))
  in
  externality External Internal;
  externality External64 External64;
  externality Internal External64;
  Printf.printf "nullability prints as: %s, %s\n"
    (doc Nullability.print Nullability.Non_null)
    (doc Nullability.print Nullability.Maybe_null);
  Printf.printf "separability prints as: %s, %s\n"
    (doc Separability.print Separability.Non_float)
    (doc Separability.print Separability.Maybe_separable)

(* The per-axis operations on the externality axis behave as those of
   [Externality], and objects are ordered with the modal axes first. *)
let () =
  section "per-axis operations on externality";
  let ext = Axis.Nonmodal Externality in
  let areality = Axis.Modal (Comonadic Areality) in
  let pr = Externality.to_string in
  Printf.printf "min: %s\n" (pr (Per_axis.min ext));
  Printf.printf "equal external external64: %b\n"
    (Per_axis.equal ext Externality.External Externality.External64);
  Printf.printf "equal internal internal: %b\n"
    (Per_axis.equal ext Externality.Internal Externality.Internal);
  Printf.printf "meet external64 internal: %s\n"
    (pr (Per_axis.meet ext Externality.External64 Externality.Internal));
  Printf.printf "join external64 internal: %s\n"
    (pr (Per_axis.join ext Externality.External64 Externality.Internal));
  (* The modal cases defer to [Mode.Crossing.Per_axis]. *)
  Printf.printf "areality: equal min max: %b\n"
    (Per_axis.equal areality (Per_axis.min areality) (Per_axis.max areality));
  Printf.printf "areality: meet min max = min: %b\n"
    (Per_axis.equal areality
       (Per_axis.meet areality (Per_axis.min areality) (Per_axis.max areality))
       (Per_axis.min areality));
  Printf.printf "areality: join min max = max: %b\n"
    (Per_axis.equal areality
       (Per_axis.join areality (Per_axis.min areality) (Per_axis.max areality))
       (Per_axis.max areality));
  let sign n = if n < 0 then "before" else if n > 0 then "after" else "same" in
  let eq : type a b. (a, b) Misc.is_eq -> string = function
    | Is_eq -> "equal"
    | Is_not_eq -> "not equal"
  in
  let linearity = Axis.Modal (Comonadic Linearity) in
  Printf.printf "areality vs linearity: %s, %s\n"
    (sign (Per_axis.compare_obj areality linearity))
    (eq (Per_axis.equal_obj areality linearity));
  Printf.printf "areality vs externality: %s, %s\n"
    (sign (Per_axis.compare_obj areality ext))
    (eq (Per_axis.equal_obj areality ext));
  Printf.printf "externality vs areality: %s, %s\n"
    (sign (Per_axis.compare_obj ext areality))
    (eq (Per_axis.equal_obj ext areality));
  Printf.printf "externality vs externality: %s, %s\n"
    (sign (Per_axis.compare_obj ext ext))
    (eq (Per_axis.equal_obj ext ext));
  Printf.printf "externality prints as: %s\n" (doc Per_axis.print_obj ext)

let () =
  section "axis sets";
  let print s = Format.asprintf "%a" Axis_set.print s in
  let areality = Axis.Modal (Comonadic Areality) in
  let linearity = Axis.Modal (Comonadic Linearity) in
  let ext = Axis.Nonmodal Externality in
  let a_l = Axis_set.add (Axis_set.singleton areality) linearity in
  let l_e = Axis_set.add (Axis_set.singleton linearity) ext in
  Printf.printf "empty: %s\n" (print Axis_set.empty);
  Printf.printf "areality and linearity: %s\n" (print a_l);
  Printf.printf "without areality: %s\n" (print (Axis_set.remove a_l areality));
  Printf.printf "without externality: %s\n" (print (Axis_set.remove a_l ext));
  Printf.printf "intersected with linearity and externality: %s\n"
    (print (Axis_set.intersection a_l l_e));
  Printf.printf "{linearity} is a subset of it: %b\n"
    (Axis_set.is_subset (Axis_set.singleton linearity) a_l);
  Printf.printf "it is a subset of {linearity}: %b\n"
    (Axis_set.is_subset a_l (Axis_set.singleton linearity));
  Printf.printf "empty is empty: %b\n" (Axis_set.is_empty Axis_set.empty);
  Printf.printf "{externality} is empty: %b\n"
    (Axis_set.is_empty (Axis_set.singleton ext))

let () =
  section "packed lattice";
  (* The packed lattice has a slot for each axis, including the middle level of
     the three-level areality axis. *)
  let with_areality areality =
    Axis_lattice.create ~areality ~linearity:Mode.Linearity.Const.Many
      ~uniqueness:Mode.Uniqueness.Const.Aliased
      ~portability:Mode.Portability.Const.Portable
      ~contention:Mode.Contention.Const.Contended
      ~forkable:Mode.Forkable.Const.Forkable
      ~yielding:Mode.Yielding.Const.Unyielding
      ~statefulness:Mode.Statefulness.Const.Stateless
      ~visibility:Mode.Visibility.Const.Immutable
      ~staticity:Mode.Staticity.Dynamic ~externality:Externality.External
  in
  let regional = with_areality Mode.Regionality.Const.Regional in
  Printf.printf "areality of a regional bound: %s\n"
    (doc Mode.Regionality.Const.print (Axis_lattice.areality regional));
  Printf.printf "global < regional < local: %b\n"
    (Axis_lattice.leq (with_areality Mode.Regionality.Const.Global) regional
    && Axis_lattice.leq regional (with_areality Mode.Regionality.Const.Local)
    && not
         (Axis_lattice.leq regional
            (with_areality Mode.Regionality.Const.Global)));
  let axis_name n =
    match Axis_lattice.axis_number_to_axis_packed n with
    | Pack axis -> Axis.name axis
    | exception Failure _ -> "invalid"
  in
  Printf.printf "axis numbers 0, 10, 11, -1: %s, %s, %s, %s\n" (axis_name 0)
    (axis_name 10) (axis_name 11) (axis_name (-1))
