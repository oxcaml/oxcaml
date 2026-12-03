(* The printing of mode-polymorphic types (see
   testsuite/tests/typing-mode-polymorphism/mode_polymorphism_printing.ml) on
   graphs of mode variables that type checking rarely builds: a mode that occurs
   twice, modes with one constant part, and constraints through a cycle of
   variables that are not printed. The modes are built through [Mode]'s
   interface and printed through [Printtyp]'s. Where no law decides the expected
   output, it records the current output. *)

open Mode
module WL = With_locality

let with_printing f =
  let was_alpha = Language_extension.(is_at_least Mode_polymorphism Alpha) in
  let was_printing = Language_extension.is_enabled Mode_polymorphism_printing in
  Language_extension.(enable Mode_polymorphism Alpha);
  Language_extension.(enable Mode_polymorphism_printing ());
  let snap = Btype.snapshot () in
  Fun.protect f ~finally:(fun () ->
      Btype.backtrack snap;
      if not was_printing
      then Language_extension.disable Mode_polymorphism_printing;
      if not was_alpha then Language_extension.disable Mode_polymorphism)

(* A generic mode variable, as generalization leaves them. *)
let gvar () : WL.lr =
  let m = WL.newvar 1 in
  WL.generalize ~current_level:0 m;
  m

let arrow ?(ret = Predef.type_int) marg mret arg =
  Btype.newgenty (Tarrow ((Nolabel, marg, mret), arg, ret, Types.commu_ok))

let a = Btype.newgenvar (Jkind.Builtin.value ~why:Univar)

let case name f =
  with_printing (fun () ->
      match Format.asprintf "%a" Printtyp.type_scheme (f ()) with
      | s -> Format.printf "%s: %s@." name s
      | exception Misc.Fatal_error -> Format.printf "%s: fatal error@." name)

let with_comonadic (m : WL.lr) c : WL.lr =
  { m with comonadic = WL.Comonadic.of_const c }

let with_monadic (m : WL.lr) c : WL.lr =
  { m with monadic = WL.Monadic.of_const c }

(* Equal variables, as unification leaves them. *)
let equal_vars () =
  let u = gvar () and v = gvar () in
  WL.submode_exn u v;
  WL.submode_exn v u;
  u, v

let () =
  (* A mode that occurs twice is named, and its later occurrences are printed
     by that name. *)
  (* CR-someday lwhite: the name is printed without a space before [as]. *)
  case "the same mode on two arrows" (fun () ->
      let m = gvar () and n = gvar () and o = gvar () in
      arrow m n (arrow ~ret:a m o a));
  (* CR-someday lwhite: the name is introduced at the occurrence that is printed
     first in evaluation order (the return mode), after its first occurrence in
     the text. *)
  case "the same mode on the argument and the return" (fun () ->
      let m = with_monadic (gvar ()) WL.Monadic.Const.legacy in
      let u = gvar () and v = gvar () in
      WL.submode_exn u v;
      arrow ~ret:(arrow m m a) u v a);
  (* CR-someday lwhite: a mode whose comonadic part is a constant, with a
     monadic part unrelated to another mode's, makes the printer fail. *)
  case "a constant comonadic part" (fun () ->
      let m = with_comonadic (gvar ()) WL.Comonadic.Const.legacy in
      arrow m (gvar ()) a);
  (* With the monadic parts equal, the constraint between the modes is printed
     through their monadic parts. *)
  case "a constant comonadic part, monadic parts equal" (fun () ->
      let u, v = equal_vars () in
      arrow (with_comonadic u WL.Comonadic.Const.min) v a);
  (* [u <= x <= v] through a cycle between [x] and [y], neither printed. *)
  case "a constraint through a cycle" (fun () ->
      let u = gvar () and v = gvar () in
      let x, y = equal_vars () in
      ignore y;
      WL.submode_exn x v;
      WL.submode_exn u x;
      arrow u v a);
  (* A return mode that is its curried mode is not printed, even when its
     comonadic part is a constant. *)
  case "a curried return mode with a constant comonadic part" (fun () ->
      let legacy_monadic () = with_monadic (gvar ()) WL.Monadic.Const.legacy in
      let p = legacy_monadic () in
      let curried =
        Ctype.curry_mode_const WL.Const.legacy (WL.Guts.get_ceil p)
      in
      let m = with_comonadic (gvar ()) (WL.Const.split curried).comonadic in
      arrow ~ret:(arrow (legacy_monadic ()) (legacy_monadic ()) a) p m a);
  (* Without preparation, the constraints between modes are unknown, and only
     names are printed. *)
  with_printing (fun () ->
      Out_type.reset ();
      let u = gvar () and v = gvar () in
      WL.submode_exn u v;
      let ty = arrow u v a in
      match Out_type.tree_of_typexp ~base:WL.Const.legacy Type_scheme ty with
      | tree ->
        Format.printf "unprepared: %a@."
          (Format_doc.compat !Oprint.out_type)
          tree
      | exception Misc.Fatal_error -> Format.printf "unprepared: fatal error@.")
