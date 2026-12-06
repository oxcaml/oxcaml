(* The environment of the start of a unit, and the inclusion check of the
   toplevel, through their interfaces. *)

let () = ignore Printtyp.type_expr

let print_outcome f =
  match f () with
  | () -> Format.printf "ok@."
  | exception exn -> (
    match Location.error_of_exn exn with
    | Some (`Ok err) -> Format.printf "%a@." Location.print_report err
    | Some `Already_displayed | None ->
      Format.printf "Exception %s@." (Printexc.to_string exn))

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, sg, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  sg, env

(* The module opened initially (normally [Stdlib]) is looked for in the visible
   directories of the load path; here, there are none, and it is reported as
   unbound. *)
let () =
  Format.printf "== initially opened module not in the load path@.";
  Load_path.init ~auto_include:Load_path.no_auto_include ~visible:[] ~hidden:[];
  print_outcome (fun () ->
      ignore
        (Typemod.initial_env
           ~loc:(Location.in_file "command line")
           ~initially_opened_module:(Some "Initial_module")
           ~open_implicit_args:[]))

(* The toplevel checks that the signature of a phrase is included in its
   simplified signature. *)
let () =
  Format.printf "== toplevel phrase@.";
  let sg, env = typecheck "let x = 1 type t = A" in
  print_outcome (fun () ->
      Includemod.check_implementation env ~modes:Includemod.modes_toplevel sg sg);
  Format.printf "== toplevel phrase with a mismatch@.";
  let sg', _ = typecheck "let x = \"a\" type t = A" in
  print_outcome (fun () ->
      Includemod.check_implementation env ~modes:Includemod.modes_toplevel sg'
        sg)
