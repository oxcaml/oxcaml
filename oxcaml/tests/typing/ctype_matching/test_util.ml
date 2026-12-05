(* Ported from Leo White (AI)'s tests that kill the mutants of typing/. *)

(* Helpers shared by the tests of [Ctype]'s matching, equality and
   subtyping corner cases. *)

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

let var () = Ctype.newvar (Jkind.Builtin.value ~why:Object_field)

(* A generalized type, as the types of values are. *)
let scheme f =
  let ty = Ctype.with_local_level f in
  Ctype.generalize ty;
  ty
