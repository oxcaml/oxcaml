(* Warnings about shadowing by an [open] and about unused extension
   constructors, in environments that the compiler only builds with warnings
   disabled (an unbound module from the approximation of recursive modules) or
   never builds (the same extension constructor added twice). *)

open Env_test_util

let () = Location.formatter_for_warnings := Format.std_formatter

let loc =
  let pos =
    { Lexing.pos_fname = "test.ml"; pos_lnum = 1; pos_bol = 0; pos_cnum = 0 }
  in
  { Location.loc_start = pos; loc_end = pos; loc_ghost = false }

let with_warnings spec f =
  let state = Warnings.backup () in
  Misc.try_finally
    (fun () ->
      ignore (Warnings.parse_options false spec);
      f ())
    ~always:(fun () -> Warnings.restore state)

(* [open M] shadows [A] when the module [A] is bound, but not when the name [A]
   is unbound (as in the approximated signature of a recursive module [A]): only
   the first lookup of [A] warns. *)
let () =
  let env =
    typecheck
      "module A = struct end module M = struct module A = struct end end"
  in
  let lookup_a_after_open what env =
    Printf.printf "%s:\n%!" what;
    with_warnings "+44" (fun () ->
        let _, _, env =
          Env.open_signature ~used_slot:(ref false) ~loc ~toplevel:false Fresh
            (Location.mknoloc (Longident.Lident "M"))
            env
        in
        ignore (Env.lookup_module ~use:true ~loc (Lident "A") env));
    Format.print_flush ()
  in
  lookup_a_after_open "A bound" env;
  lookup_a_after_open "A unbound"
    (Env.enter_unbound_module "A"
       (Mod_unbound_illegal_recursion { container = Some "A"; unbound = "A" })
       env)

(* An extension constructor added twice to the environment (with the
   unused-declaration checks) is reported unused once. *)
let () =
  let env = typecheck "type e = .." in
  let lexbuf = Lexing.from_string "type e += B" in
  Location.init lexbuf "test.ml";
  let id, ext =
    match Typemod.type_structure env (Parse.implementation lexbuf) with
    | _, [Sig_typext (id, ext, _, _)], _, _, _, _ -> id, ext
    | _ -> assert false
  in
  Printf.printf "B added twice:\n%!";
  with_warnings "+38" (fun () ->
      Typecore.reset_delayed_checks ();
      let env = Env.add_extension ~check:true ~rebind:false id ext env in
      ignore (Env.add_extension ~check:true ~rebind:false id ext env);
      Typecore.force_delayed_checks ());
  Format.print_flush ()
