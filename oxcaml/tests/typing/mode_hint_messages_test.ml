(* The messages of mode errors for hints that source programs don't produce (or
   not in that position): each case builds two hinted constant modes whose
   submode fails, and prints the error as the type checker would report it. The
   messages can be judged on their own; a comment says which hint each case is
   about. Errors that source programs produce are expect tests, e.g.
   testsuite/tests/typing-modes/error_explanations.ml. *)

[@@@ocaml.warning "-18"]

open Mode
module W = With_regionality
module WL = With_locality

let () = Mode.print_longident := Printtyp.Doc.longident

let loc line =
  let pos =
    { Lexing.pos_fname = "f.ml"; pos_lnum = line; pos_bol = 0; pos_cnum = 0 }
  in
  { Location.loc_start = pos;
    loc_end = { pos with pos_cnum = 3 };
    loc_ghost = false
  }

(* The thing whose modes are compared, at line 1. *)
let pp : Hint.pinpoint = loc 1, Expression

(* Another thing mentioned by a hint, at line 2. *)
let pp2 desc : Hint.pinpoint = loc 2, desc

let case name f =
  Printf.printf "--- %s\n" name;
  match f () with
  | () -> print_endline "no error"
  | exception e -> (
    match Location.error_of_exn e with
    | Some (`Ok err) -> Format.printf "%a@." Location.print_report err
    | _ -> raise e)

(* [local <= global] fails, with hints on either side. *)
let local ?hint ?morph () =
  let m = Regionality.of_const ?hint Local in
  match morph with None -> m | Some h -> Regionality.apply_hint h m

let global ?hint ?morph () =
  let m = Regionality.of_const ?hint Global in
  match morph with None -> m | Some h -> Regionality.apply_hint h m

let local_le_global ?(pp = pp) ?hint_l ?morph_l ?hint_r ?morph_r () =
  Regionality.submode_err pp
    (local ?hint:hint_l ?morph:morph_l ())
    (global ?hint:hint_r ?morph:morph_r ())

let () =
  case "a structure is the thing compared" (fun () ->
      local_le_global ~pp:(loc 1, Structure) ());
  (* CR-someday lwhite: "the highlighted is expected" is missing a noun (an
     unknown pinpoint has no description). *)
  case "the thing compared is unknown, and the left mode has a hint" (fun () ->
      local_le_global ~pp:(loc 1, Unknown) ~hint_l:Stack_expression ());
  case "legacy mode of a top-level clause" (fun () ->
      local_le_global ~hint_l:(Legacy Toplevel) ());
  case "legacy mode of a compilation unit" (fun () ->
      local_le_global ~hint_l:(Legacy Compilation_unit) ());
  (* The pinpoint isn't a class, so the message says the mode comes from a
     class. *)
  case "legacy mode of a class" (fun () ->
      local_le_global ~hint_l:(Legacy Class) ());
  case "spliced" (fun () -> local_le_global ~hint_l:(Spliced Comonadic) ());
  case "contained in an array, on the left" (fun () ->
      local_le_global
        ~morph_l:
          (Contains_l
             ( Comonadic,
               { containing = Array Modality; contained = pp2 Expression } ))
        ());
  case "contained in a tuple, on the right" (fun () ->
      local_le_global
        ~morph_r:
          (Contains_r
             (Comonadic, { containing = Tuple; contained = pp2 Expression }))
        ());
  (* A closure whose closed-over value has no location. *)
  case "closing over something without a location" (fun () ->
      local_le_global
        ~morph_l:
          (Close_over
             ( Comonadic,
               { closure = Location.none, Function;
                 closed = Location.none, Expression
               } ))
        ());
  case "used in something without a location" (fun () ->
      local_le_global ~hint_r:(Is_used_in (Location.none, Expression)) ());
  (* An unknown pinpoint can't be described, which is an internal error.
     CR-someday lwhite: the message is left as "because " followed by the
     internal-error note, which ends in "..". *)
  case "used in something unknown" (fun () ->
      local_le_global ~hint_r:(Is_used_in (loc 2, Unknown)) ())

(* The join (resp. meet) of hinted incomparable modes on a single axis: the
   error is explained by one of them, so the mode in the message is weaker
   (resp. stronger) than the join (resp. meet). The type checker only builds
   such joins and meets on products (see
   testsuite/tests/typing-modes/error_explanations.ml). The hints are arbitrary:
   only the choice between them matters. *)
let () =
  case "a join of shareable and corruptible, on the left" (fun () ->
      Portability.submode_err pp
        (Portability.join
           [ Portability.of_const ~hint:Stack_expression Shareable;
             Portability.of_const ~hint:(Legacy Toplevel) Corruptible ])
        (Portability.of_const Portable));
  (* Only corruptible is not below shareable. *)
  case "a join of shareable and corruptible, on the left, expected shareable"
    (fun () ->
      Portability.submode_err pp
        (Portability.join
           [ Portability.of_const ~hint:Stack_expression Shareable;
             Portability.of_const ~hint:(Legacy Toplevel) Corruptible ])
        (Portability.of_const Shareable));
  case "a meet of shareable and corruptible, on the right" (fun () ->
      Portability.submode_err pp
        (Portability.of_const Nonportable)
        (Portability.meet
           [ Portability.of_const ~hint:Function_return Shareable;
             Portability.of_const ~hint:Tailcall_argument Corruptible ]))

(* Hints on the staticity axis: [dynamic <= static] fails. *)
let () =
  let static () = Staticity.of_const Static in
  case "a value from another compilation unit" (fun () ->
      Staticity.submode_err pp
        (Staticity.of_const
           ~hint:(Cmx_not_guaranteed (Some (Compilation_unit.of_string "Foo")))
           Dynamic)
        (static ()));
  case "a value from a parameter compilation unit" (fun () ->
      Staticity.submode_err pp
        (Staticity.of_const ~hint:(Cmx_not_guaranteed None) Dynamic)
        (static ()))

(* Forcing a lazy value: [aliased <= unique] fails. *)
let () =
  List.iter
    (fun (name, desc) ->
      case name (fun () ->
          Uniqueness.submode_err
            (loc 1, desc)
            (Uniqueness.of_const Aliased)
            (Uniqueness.of_const ~hint:Lazy_forced Unique)))
    [ "forcing a lazy value, which is the thing compared", Hint.Lazy;
      "forcing a lazy value, which is an expression", Expression ]

(* Allocations: a value of mode [m] allocated (by
   [with_locality_as_regionality]) at a variable mode [v], so that the
   allocation must be at least as local as [m] allows. *)
let regional : W.Const.t =
  { W.Const.legacy with areality = Regionality.Const.Regional }

let allocation txt : Hint.allocation = { txt; loc = loc 2 }

(* The allocation is local because the allocated value is regional. *)
let allocated_left name txt =
  case (name ^ ", on the left") (fun () ->
      let v = WL.newvar 0 in
      W.submode_exn (W.of_const regional)
        (with_locality_as_regionality ~allocation:(allocation txt) v);
      WL.submode_err pp v (WL.of_const WL.Const.legacy))

(* The allocation must be global because the allocated value must be at most
   regional. *)
let allocated_right name txt =
  case (name ^ ", on the right") (fun () ->
      let v = WL.newvar 0 in
      W.submode_exn
        (with_locality_as_regionality ~allocation:(allocation txt) v)
        (W.of_const regional);
      WL.submode_err pp (WL.of_const WL.Const.max) v)

let () =
  allocated_left "an optional argument wrapper" Optional_argument;
  allocated_left "a partial application on omittable parameters"
    Function_coercion;
  allocated_left "a projection from a float record" Float_projection;
  allocated_right "a projection from a float record" Float_projection;
  allocated_left "a partial application capturing a value"
    Captured_by_partial_application;
  allocated_right "a partial application capturing a value"
    Captured_by_partial_application
