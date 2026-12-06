(* Ported from Leo White (AI)'s coverage tests and his tests that kill the
   mutants of mode.ml and jkind.ml, with the internals of [Mode] that they need
   exposed in [Mode.For_testing], and without the functor hints, which main
   doesn't have. *)

(* The adjoints of morphism hints are inverse: taking the right (resp. left)
   adjoint of a hint and then the left (resp. right) adjoint of the result gives
   back the hint and its pinpoint, for each kind of hint that has an adjoint.
   The pinpoints in the hints differ from the one they're taken at, so that the
   adjoint must swap them; hints that determine the pinpoint they're taken at
   (closures) are taken at that one. *)

open Mode
module H = For_testing.Hint_morph

let loc line =
  let pos =
    { Lexing.pos_fname = "f.ml"; pos_lnum = line; pos_bol = 0; pos_cnum = 0 }
  in
  { Location.loc_start = pos; loc_end = pos; loc_ghost = false }

let pp : Hint.pinpoint = loc 1, Expression

let closure : Hint.closure_details =
  { closure = loc 2, Function; closed = loc 3, Expression }

let other : Hint.pinpoint = loc 5, Expression

let parameter : Hint.parameter =
  { label = Labelled "x"; index_in_callee_arrow_type = 0 }

let allocation : Hint.allocation = Location.mknoloc Hint.Optional_argument

let containing : Hint.containing = Record ("f", Modality)

let check name ok =
  Printf.printf "%s: %s\n" name (if ok then "inverse" else "NOT INVERSE")

let left_first ?(at = pp) name (h : (allowed * disallowed) Hint.morph) =
  let pp', h' = H.right_adjoint at h in
  check name (H.left_adjoint pp' h' = (at, h))

let right_first ?(at = pp) name (h : (disallowed * allowed) Hint.morph) =
  let pp', h' = H.left_adjoint at h in
  check name (H.right_adjoint pp' h' = (at, h))

let () =
  left_first "skip" Skip;
  left_first "crossing" Crossing;
  left_first ~at:closure.closure "close over, comonadic"
    (Close_over (Comonadic, closure));
  left_first ~at:closure.closure "close over, monadic"
    (Close_over (Monadic, closure));
  left_first "parameter to argument, monadic"
    (Parameter_to_argument (Monadic, { parameter; callee = other }));
  left_first "argument to parameter, comonadic"
    (Argument_to_parameter (Comonadic, { parameter; argument = other }));
  left_first "allocation, on the left" (Allocation_l allocation);
  left_first "allocation" (Allocation allocation);
  left_first "contains, comonadic"
    (Contains_l (Comonadic, { containing; contained = other }));
  left_first "contains, monadic"
    (Contains_r (Monadic, { containing; contained = other }));
  left_first "is contained by, comonadic"
    (Is_contained_by (Comonadic, { containing; container = other }));
  left_first "is contained by, monadic"
    (Is_contained_by (Monadic, { containing; container = other }));
  right_first ~at:closure.closed "is closed by, comonadic"
    (Is_closed_by (Comonadic, closure));
  right_first ~at:closure.closed "is closed by, monadic"
    (Is_closed_by (Monadic, closure));
  right_first "parameter to argument, comonadic"
    (Parameter_to_argument (Comonadic, { parameter; callee = other }));
  right_first "argument to parameter, monadic"
    (Argument_to_parameter (Monadic, { parameter; argument = other }));
  right_first "allocation, on the right" (Allocation_r allocation);
  right_first "allocation, from the right" (Allocation allocation);
  right_first "contains, comonadic, from the right"
    (Contains_r (Comonadic, { containing; contained = other }));
  right_first "contains, monadic, from the right"
    (Contains_l (Monadic, { containing; contained = other }));
  right_first "is contained by, comonadic, from the right"
    (Is_contained_by (Comonadic, { containing; container = other }));
  right_first "is contained by, monadic, from the right"
    (Is_contained_by (Monadic, { containing; container = other }))
