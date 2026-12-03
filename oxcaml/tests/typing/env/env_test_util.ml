(* Helpers shared by the environment unit tests. *)

(* Link the printers that the type checker calls through references. *)
let () = ignore Printtyp.type_expr

(* Type-check [src] in [env], returning the extended environment. *)
let typecheck ?(env = Lazy.force Env.initial) src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env = Typemod.type_structure env str in
  env

let lid s =
  match String.split_on_char '.' s with
  | [] -> assert false
  | x :: l ->
    List.fold_left
      (fun lid s ->
        Longident.Ldot (Location.mknoloc lid, Location.mknoloc s))
      (Longident.Lident x) l

(* The path that [name] (a value) refers to in [env]. *)
let value_path env name = fst (Env.find_value_by_name (lid name) env)

let module_path env name = fst (Env.find_module_by_name_lazy (lid name) env)

let ident_of = function
  | Path.Pident id -> id
  | _ -> assert false

(* What [f ()] does, for a test's output: its result, or the exception it
   raises. *)
let outcome f show =
  Format.print_flush ();
  match f () with
  | x -> show x
  | exception Not_found -> "not found"
  | exception Misc.Fatal_error -> "fatal error"
  | exception Invalid_argument s -> "invalid argument: " ^ s
  | exception Assert_failure _ -> "assertion failure"

let found _ = "found"
