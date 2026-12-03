(* Type constructors applied to arguments that violate their constraints,
   as in [string c] below, where [c]'s parameter must be a list. The
   type-checker rejects such types, so they are built here. They can't be
   expanded: subtyping treats them as abstract, and their kind can't be
   computed from their declaration. Well-formed applications are shown for
   comparison. *)

let () = ignore Printtyp.type_expr

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

let env =
  typecheck
    "type 'a c = 'a constraint 'a = 'b list\n\
     type 'a p = private 'a constraint 'a = 'b list\n\
     type 'a r = { x : 'a } constraint 'a = 'b list"

let apply name arg =
  let path, _ = Env.find_type_by_name (Longident.Lident name) env in
  Ctype.newconstr path [ arg ]

let int_list = Ctype.newconstr Predef.path_list [ Predef.type_int ]

let subtype name arg =
  let ty = apply name arg in
  let result =
    match Ctype.subtype env ty int_list () with
    | () -> "yes"
    | exception (Ctype.Subtype _ | Ctype.Unify _) -> "no"
  in
  Printf.printf "%s %s <: int list: %s\n"
    (Format.asprintf "%a" Printtyp.type_expr arg)
    name result

let kind arg =
  let jkind = Ctype.type_jkind env (apply "r" arg) in
  Printf.printf "kind of %s r: %s\n"
    (Format.asprintf "%a" Printtyp.type_expr arg)
    (Format_doc.asprintf "%a" (Jkind.format env) jkind)

let () =
  (* A public abbreviation. *)
  subtype "c" int_list;
  subtype "c" Predef.type_string;
  (* A private abbreviation. *)
  subtype "p" int_list;
  subtype "p" Predef.type_string;
  (* A record, whose kind has with-bounds on its parameter. *)
  kind int_list;
  kind Predef.type_string
