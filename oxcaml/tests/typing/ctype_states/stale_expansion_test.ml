(* Expanding an abbreviation whose memorized expansion can't be lowered to the
   level of the type being expanded. [t] expands to [h], whose scope is newer
   than [t]'s; an occurrence of [t] at a level below [h]'s scope is built here
   (the type-checker would have expanded it away when lowering its level). Its
   expansion must not reuse the expansion memorized for an occurrence at a
   higher level, which would need lowering [h] out of its scope: [t] is expanded
   again instead. *)

let () = ignore Printtyp.type_expr

let typecheck env src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env = Typemod.type_structure env str in
  env

let () =
  let env =
    Ctype.with_local_level (fun () ->
        typecheck (Lazy.force Env.initial) "type h")
  in
  let env = typecheck env "type t = h" in
  let path name = fst (Env.find_type_by_name (Longident.Lident name) env) in
  let h_scope = Path.scope (path "h") in
  let occurrence level =
    Btype.newty2 ~level (Tconstr (path "t", [], ref Types.Mnil))
  in
  let show ty = Format.asprintf "%a" Printtyp.type_expr ty in
  let above = Ctype.expand_head env (occurrence (h_scope + 1)) in
  Printf.printf "t above h's scope expands to: %s\n" (show above);
  let below = Ctype.expand_head env (occurrence (h_scope - 1)) in
  Printf.printf "t below h's scope expands to: %s\n" (show below);
  Printf.printf "expanded again: %b\n" (not (Types.eq_type above below))
