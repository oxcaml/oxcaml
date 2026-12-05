(* Removing a module from a module type, given an environment that doesn't
   bind it: an alias to it can't be replaced by its type. (The compiler
   always removes modules that its environment binds.) *)

let () =
  let env = Lazy.force Env.initial in
  let gone = Ident.create_local "Gone" in
  Printf.printf "alias to an unbound removed module: %s\n"
    (match Mtype.nondep_supertype env [ gone ] (Mty_alias (Pident gone)) with
     | _ -> "removed"
     | exception Ctype.Nondep_cannot_erase id ->
       "cannot erase " ^ Ident.name id)
