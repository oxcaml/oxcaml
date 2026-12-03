(* [Ctype.matches ~expand_error_trace:true]: the compiler only calls
   [Ctype.matches] with [~expand_error_trace:false] (in [Typedecl]), so the
   expanded error trace is tested here. *)

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

let to_string ty = Format.asprintf "%a" Printtyp.type_expr ty

let expanded_to_string (e : Errortrace.expanded_type) =
  Printf.sprintf "%s (expanded %s)" (to_string e.ty) (to_string e.expanded)

let print_result name = function
  | Ctype.All_good -> Printf.printf "%s: all good\n" name
  | Ctype.Jkind_mismatch _ -> Printf.printf "%s: jkind mismatch\n" name
  | Ctype.Unification_failure err ->
    Printf.printf "%s: unification failure\n" name;
    List.iter
      (function
        | Errortrace.Diff { got; expected } ->
          Printf.printf "  got %s\n  expected %s\n" (expanded_to_string got)
            (expanded_to_string expected)
        | _ -> print_endline "  other")
      err.trace

let () =
  let env = typecheck "type t = int list" in
  let path, _ = Env.find_type_by_name (Longident.Lident "t") env in
  let t = Ctype.newconstr path [] in
  let var () = Ctype.newvar (Jkind.Builtin.value ~why:Object_field) in
  (* ['a list] does not match [t], which instantiates ['a] to [int]. *)
  let ty () = Ctype.newconstr Predef.path_list [var ()] in
  print_result "unexpanded"
    (Ctype.matches ~expand_error_trace:false env (ty ()) t);
  print_result "expanded" (Ctype.matches ~expand_error_trace:true env (ty ()) t);
  (* ['a list] matches ['b list]. *)
  print_result "generic"
    (Ctype.matches ~expand_error_trace:true env (ty ()) (ty ()))

(* [Ctype.all_distinct_vars] and [Ctype.is_moregeneral] with [inst_nongen:false]
   are only used by the toplevel's printers, and the testsuite's toplevel tests
   run the bytecode toplevel, which is not instrumented. *)
let () =
  let env = Lazy.force Env.initial in
  let var () = Ctype.newvar (Jkind.Builtin.value ~why:Object_field) in
  let v = var () in
  let check name tys =
    Printf.printf "all_distinct_vars %s: %b\n" name
      (Ctype.all_distinct_vars env tys)
  in
  check "[a; b]" [v; var ()];
  check "[a; a]" [v; v];
  check "[a; int]" [v; Predef.type_int];
  let list ty = Ctype.newconstr Predef.path_list [ty] in
  let scheme = Ctype.with_local_level (fun () -> list (var ())) in
  Ctype.generalize scheme;
  Printf.printf "is_moregeneral false ('a list) (int list): %b\n"
    (Ctype.is_moregeneral env false scheme (list Predef.type_int));
  Printf.printf "is_moregeneral false ('a list) ('_b list): %b\n"
    (Ctype.is_moregeneral env false scheme (list (var ())));
  Printf.printf "is_moregeneral false ('_b list) (int list): %b\n"
    (Ctype.is_moregeneral env false (list (var ())) (list Predef.type_int));
  Printf.printf "is_moregeneral true ('_b list) (int list): %b\n"
    (Ctype.is_moregeneral env true (list (var ())) (list Predef.type_int))
