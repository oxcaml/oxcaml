(* The current compilation unit: none is set at first, and once one is, only it
   is current, only identifiers (not longer paths) can name it, and local
   identifiers get symbols in it. *)

let fatal what g =
  Format.print_flush ();
  match g () with
  | _ -> Printf.printf "%s: no error\n%!" what
  | exception Misc.Fatal_error -> Printf.printf "%s: fatal error\n%!" what

let foo = Compilation_unit.of_string "Foo"

let bar = Compilation_unit.of_string "Bar"

let () =
  Current_unit.unset ();
  fatal "get_cu_exn without a unit" Current_unit.get_cu_exn;
  Printf.printf "Foo is current without a unit: %b\n"
    (Current_unit.is_current foo);
  Current_unit.set (Unit_info.make_dummy ~input_name:"foo.ml" foo);
  Printf.printf "Foo, Bar are current in Foo: %b, %b\n"
    (Current_unit.is_current foo)
    (Current_unit.is_current bar);
  let foo_id = Ident.create_persistent "Foo" in
  Printf.printf "Foo, Foo.x are the current unit in Foo: %b, %b\n"
    (Current_unit.Name.is_path (Pident foo_id))
    (Current_unit.Name.is_path (Pdot (Pident foo_id, "x")));
  (* The symbol of a local identifier is named after its unique name. *)
  let x = Ident.create_local "x" in
  Printf.printf "symbol of x in Foo is Foo's %s: %b\n" "x_<stamp>"
    (Symbol.equal
       (Current_unit.symbol_for_local_ident x)
       (Symbol.for_name foo (Ident.unique_name x)));
  Current_unit.unset ()
