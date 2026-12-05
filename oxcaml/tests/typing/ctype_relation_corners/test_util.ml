(* Helpers shared by the tests of corner cases of [Ctype]'s type relations. *)

(* Link the printers that [Ctype] calls through references. *)
let () = ignore Printtyp.type_expr

let typecheck src =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let _, _, _, _, _, env =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  env

let to_string ty = Format.asprintf "%a" Printtyp.type_expr ty

let var () = Ctype.newvar (Jkind.Builtin.value ~why:Object_field)

let constr env name args =
  Ctype.newconstr (fst (Env.find_type_by_name (Longident.Lident name) env)) args

let manifest env name =
  Option.get
    (snd (Env.find_type_by_name (Longident.Lident name) env)).type_manifest

(* A closed variant type with the given fields and row. *)
let variant ?(more = Ctype.newty Tnil) fields =
  Ctype.newty
    (Tvariant
       (Types.create_row ~fields ~more ~closed:true ~fixed:None ~name:None))

(* A public method of an object type (whose type, like those of methods
   written in source, is a [Tpoly]). *)
let field name ty rest =
  Ctype.newty (Tfield (name, Types.field_public, Ctype.newmono ty, rest))

let obj fields = Ctype.newty (Tobject (fields, ref None))

let unifies env ty1 ty2 =
  match Ctype.unify env ty1 ty2 with
  | () -> true
  | exception Ctype.Unify _ -> false
