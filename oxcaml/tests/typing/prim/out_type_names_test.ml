(* Parts of [Out_type]'s interface that only tools use:
   - [Ident_conflicts.exists] says whether naming identifiers for printing had
     to disambiguate some;
   - [tree_of_module ~ellipsis:true] elides the contents of a module. *)

let () = ignore Printtyp.type_expr

let typecheck env src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env = Typemod.type_structure env str in
  env

let print_value env name =
  let _, vd = Env.find_value_by_name (Longident.Lident name) env in
  Format.printf "%s : %a@." name
    (fun ppf ty ->
      Printtyp.wrap_printing_env ~error:false env (fun () ->
        Printtyp.type_scheme ppf ty))
    vd.val_type

let () =
  (* As in a toplevel session that redefines [t]. *)
  let env = typecheck (Lazy.force Env.initial) "type t = A let a = A" in
  let env = typecheck env "type t = B let f (y : t) = (a, y)" in
  Out_type.Ident_conflicts.reset ();
  print_value env "f";
  Format.printf "conflicts: %b@." (Out_type.Ident_conflicts.exists ());
  Out_type.Ident_conflicts.reset ();
  Format.printf "conflicts after reset: %b@."
    (Out_type.Ident_conflicts.exists ())

let () =
  let env = typecheck (Lazy.force Env.initial) "module M = struct type t end" in
  let path, md, _ =
    Env.lookup_module ~loc:Location.none (Longident.Lident "M") env
  in
  let id = match path with Pident id -> id | _ -> assert false in
  let print name tree =
    Format.printf "%s: %a@." name (Format_doc.compat !Oprint.out_sig_item) tree
  in
  print "module" (Out_type.tree_of_module id md Trec_not);
  print "module, with ellipsis"
    (Out_type.tree_of_module id ~ellipsis:true md Trec_not)
