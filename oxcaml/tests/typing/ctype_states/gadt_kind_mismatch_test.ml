(* [Ctype.unify_gadt] when a pattern's type variable has a kind that the
   expected type is not known to have, so that the variable can't be
   instantiated: as the kinds may still intersect, the variable becomes a fresh
   abstract type equal to the expected type (["$0"]) rather than an error being
   raised. Under a splice, where no equation can be added, the abstract type is
   unrelated to the expected one. The type-checker doesn't reach these states
   (the kinds of annotations are checked when they are translated), so they are
   built here. *)

let () = ignore Printtyp.type_expr

let immediate env : Types.jkind_lr =
  let lexbuf = Lexing.from_string "type t : immediate" in
  match Parse.implementation lexbuf with
  | [{ pstr_desc = Pstr_type (_, [decl]); _ }] ->
    Jkind.of_annotation ~context:(Type_variable "a") env
      (Option.get decl.ptype_jkind_annotation)
  | _ -> assert false

let unify name env ~pat ~expected =
  let penv =
    Ctype.Pattern_env.make env
      ~equations_scope:(Ctype.get_current_level ())
      ~in_counterexample:false
  in
  Printf.printf "%s: %s\n" name
    (match Ctype.unify_gadt penv ~pat ~expected with
    | _ -> Format.asprintf "unified, pattern type %a" Printtyp.type_expr pat
    | exception Ctype.Unify _ -> "not unifiable"
    | exception Not_found -> "exception Not_found")

let () =
  let env = Lazy.force Env.initial in
  (* A type constructor without a declaration, as when its cmi is missing: its
     kind is unknown, so it may be immediate. CR-someday:
     [Ctype.is_aliasable_ty] raises [Not_found] looking up its declaration (as
     in testsuite/tests/typing-missing-cmi-3/ gadt_equation_missing_type.ml); it
     should be treated as abstract. *)
  let missing =
    Ctype.newconstr
      (Path.Pident (Ident.create_local "missing"))
      [Predef.type_int]
  in
  unify "immediate variable, int missing" env
    ~pat:(Ctype.newvar (immediate env))
    ~expected:missing;
  (* [string] is not known to be immediate, but its kind [immutable_data]
     intersects [immediate]. *)
  unify "immediate variable, string" env
    ~pat:(Ctype.newvar (immediate env))
    ~expected:Predef.type_string;
  (* The same under a splice, in a pattern inside a quotation. *)
  let quoted = Env.enter_quote env in
  unify "under a splice: immediate variable, string" quoted
    ~pat:(Btype.new_splice_ty (Ctype.newvar (immediate env)))
    ~expected:(Btype.new_splice_ty Predef.type_string)
