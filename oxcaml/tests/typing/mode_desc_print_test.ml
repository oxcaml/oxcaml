(* The printing of the morphisms between mode variables, which [Out_type] uses
   to print mode-polymorphic types (see
   testsuite/tests/typing-mode-polymorphism/mode_polymorphism_printing.ml): a
   meet with a constant prints the axes the constant restricts, and other
   morphisms are printed by name, applied to the variable. Here the morphisms
   are those of mode variables built through [Mode]'s interface. Each line gives
   the case, the expected result and the actual result. *)

open Mode
module WL = With_locality

let check name ~expected f =
  let s = Btype.snapshot () in
  let actual = Fun.protect ~finally:(fun () -> Btype.backtrack s) f in
  Printf.printf "%s: expected %s, got %s\n" name expected actual

let var ppf s = Format_doc.fprintf ppf "%s" s

let print_co f =
  Format_doc.asprintf "%a" (WL.pretty_print_comonadic_morph var "'m") f

let print_mo f =
  Format_doc.asprintf "%a" (WL.pretty_print_monadic_morph var "'m") f

(* The morphism from the variable of a mode built from a fresh variable. *)
let comonadic_morph (m : _ WL.Comonadic.t) =
  match WL.get_comonadic_desc m with
  | Amodevar (Amorphvar (_, f)) -> print_co f
  | Amode _ | Amodejoin _ | Amodemeet _ -> "not a variable"

let monadic_morph (m : _ WL.Monadic.t) =
  match WL.get_monadic_desc m with
  | Amodevar (Amorphvar (_, f)) -> print_mo f
  | Amode _ | Amodejoin _ | Amodemeet _ -> "not a variable"

let () =
  (* A meet with the maximum restricts nothing. *)
  check "meet with the comonadic maximum" ~expected:"'m" (fun () ->
      print_co (WL.meet_const_morph WL.Comonadic.Const.max));
  check "meet with portable" ~expected:"'m mod portable" (fun () ->
      print_co
        (WL.meet_const_morph
           { WL.Comonadic.Const.max with portability = Portable }));
  (* The monadic fragment's order is reversed, so its meet is the user's
     join. *)
  check "monadic meet with contended" ~expected:"'m mod contended" (fun () ->
      print_mo
        (WL.meet_const_morph
           { WL.Monadic.Const.min with contention = Contended }));
  (* CR-someday lwhite: the other morphisms are printed with internal names,
     which users can't make sense of (the expected results say what they should
     describe). *)
  check "the comonadic fragment of the monadic dual of a variable"
    ~expected:"the closure of 'm" (fun () ->
      let v = WL.newvar 0 in
      comonadic_morph
        (WL.monadic_to_comonadic_max (WL.Monadic.disallow_right v.monadic)));
  check "the monadic fragment of the comonadic dual of a variable"
    ~expected:"the monadic dual of 'm" (fun () ->
      let v = WL.newvar 0 in
      monadic_morph (WL.comonadic_to_monadic_min v.comonadic));
  check "the comonadic fragment of a mode with portability set to a variable"
    ~expected:"'m on portability" (fun () ->
      let u = Portability.newvar 0 in
      comonadic_morph (WL.min_with_comonadic Portability u).comonadic);
  check "the monadic fragment of a mode with contention set to a variable"
    ~expected:"'m on contention" (fun () ->
      let u = Contention.newvar 0 in
      monadic_morph (WL.min_with_monadic Contention u).monadic)
