(* Using a nonportable value through an alias to a module from another
   compilation unit is a use of that module: the locks between the function
   and the toplevel are walked. *)
let (bad @ portable) () =
  let module N = struct module L = Persistent_alias_lib end in
  N.L.f ()
