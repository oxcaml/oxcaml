(* Helpers shared by the [Ctype] unit tests. *)

(* Link the printers that [Jkind] and [Ctype] call through references. *)
let () = ignore Printtyp.type_expr

(* Type-check [src], returning the extended environment. *)
let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

let decl env name = snd (Env.find_type_by_name (Longident.Lident name) env)

(* The manifest of the type abbreviation [name]. *)
let manifest env name = Option.get (decl env name).type_manifest

(* The type [name], without arguments. *)
let constr env name =
  Ctype.newconstr (fst (Env.find_type_by_name (Longident.Lident name) env)) []

(* The kind of the annotation [annot]. *)
let annot env annot : Types.jkind_lr =
  let lexbuf = Lexing.from_string ("type t : " ^ annot) in
  match Parse.implementation lexbuf with
  | [{ pstr_desc = Pstr_type (_, [decl]); _ }] ->
    Jkind.of_annotation ~context:(Type_variable "a") env
      (Option.get decl.ptype_jkind_annotation)
  | _ -> assert false

let type_to_string ty = Format.asprintf "%a" Printtyp.type_expr ty
