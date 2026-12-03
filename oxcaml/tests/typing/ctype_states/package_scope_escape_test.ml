(* [Ctype.check_scope_escape] on first-class module types whose module type
   path is newer than the level being checked. The compiler only checks the
   types of pattern variables and of patterns this way, and these never
   mention a module type introduced in the pattern, so this is tested here.
   A path that is out of scope escapes, unless it is an alias of a path that
   is in scope. *)

let () = ignore Printtyp.type_expr

let typecheck env src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env = Typemod.type_structure env str in
  env

let () =
  let outer =
    typecheck (Lazy.force Env.initial)
      "module M = struct module type S = sig end end"
  in
  (* Typed one level deeper, [N] and [X] have a newer scope than [M]. *)
  let env =
    Ctype.with_local_level (fun () ->
      typecheck outer
        "module N = M\n\
         module X = struct module type S = sig end end")
  in
  let path name =
    let lid = Longident.unflatten (String.split_on_char '.' name) in
    Env.lookup_modtype_path ~loc:Location.none (Option.get lid) env
  in
  (* Check at the level of [M]'s definition. *)
  let level = Path.scope (path "M.S") in
  let check name =
    let ty =
      Btype.newgenty (Tpackage { pack_path = path name; pack_cstrs = [] })
    in
    match Ctype.check_scope_escape env level ty with
    | () -> Printf.printf "(module %s): in scope\n" name
    | exception Ctype.Escape _ -> Printf.printf "(module %s): escapes\n" name
  in
  check "M.S";
  check "N.S";
  check "X.S"
