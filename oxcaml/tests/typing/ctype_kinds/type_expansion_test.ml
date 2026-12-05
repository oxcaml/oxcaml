(* Expanding types through [Ctype]'s interface: [full_expand] without forgetting
   scopes, and [extract_concrete_typedecl] under a [Tpoly] (the type of a method
   or a polymorphic field), which the type checker always instantiates before
   asking. *)

open Ctype_test_util

let env = typecheck {|
type t = int list
type r = { x : int }
type s = r
|}

let () =
  (* [full_expand] expands the head of [t] to its definition. *)
  Printf.printf "full_expand t: %s\n"
    (type_to_string
       (Ctype.full_expand ~may_forget_scope:false env (constr env "t")))

let extraction env ty =
  match Ctype.extract_concrete_typedecl env ty with
  | Typedecl (p0, p, _) ->
    Printf.sprintf "%s, defined as %s" (Path.name p0) (Path.name p)
  | Has_no_typedecl -> "no declaration"
  | May_have_typedecl -> "may have a declaration"

let () =
  (* The declaration of [s] under a [Tpoly] without variables is that of [s],
     whose concrete declaration is [r]. *)
  let poly = Btype.newgenty (Tpoly (constr env "s", [])) in
  Printf.printf "extract_concrete_typedecl (poly s): %s\n" (extraction env poly)
