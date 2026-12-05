(* Type-checking parse trees with [repr_] types where the parser doesn't allow
   them, as ppx rewriters can produce: each case parses a program, replaces the
   manifest of the type [u] with [(repr_ 'a). 'a] and the type of the field [f]
   with ['b. (repr_ 'a). 'a], and prints the signature that the type checker
   infers, or the error that it reports. *)

open Parsetree

let () = ignore Printtyp.type_expr

let print_outcome f =
  Format.printf "@?";
  (match f () with
   | sg -> Format.printf "%a@." Printtyp.signature sg
   | exception Misc.Fatal_error -> Format.printf "Fatal error@."
   | exception exn ->
     (match Location.error_of_exn exn with
      | Some (`Ok err) -> Format.printf "%a@." Location.print_report err
      | Some `Already_displayed | None ->
        Format.printf "Exception %s@." (Printexc.to_string exn)));
  Format.printf "@?"

let repr_type =
  let open Ast_helper in
  Typ.mk (Ptyp_repr ([ Location.mknoloc "a" ], Typ.var "a" None))

let mapper =
  let default = Ast_mapper.default_mapper in
  { default with
    type_declaration =
      (fun m decl ->
        let decl = default.type_declaration m decl in
        if decl.ptype_name.txt = "u"
        then { decl with ptype_manifest = Some repr_type }
        else decl);
    label_declaration =
      (fun m ld ->
        let ld = default.label_declaration m ld in
        if ld.pld_name.txt = "f"
        then
          { ld with
            pld_type =
              Ast_helper.Typ.poly [ Location.mknoloc "b", None ] repr_type
          }
        else ld)
  }

let check name src =
  Format.printf "== %s@." name;
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let str = mapper.Ast_mapper.structure mapper str in
  print_outcome (fun () ->
    Typetexp.TyVarEnv.reset ();
    let _, sg, _, _, _, _ =
      Typemod.type_structure (Lazy.force Env.initial) str
    in
    sg)

let () =
  Language_extension.enable Layout_poly Language_extension.Alpha;
  (* CR-someday: the type checker fails on a type whose layout is a layout
     variable, and on a record field whose type is one, instead of reporting
     an error. *)
  check "a type whose layout is a layout variable" "type u = int";
  check "a record field whose layout is a layout variable"
    "type t = { f : int }";
  check "an inline record field whose layout is a layout variable"
    "type t = A of { f : int }";
  check "an unboxed record field whose layout is a layout variable"
    "type t = #{ f : int }";
  check "an extension constructor field whose layout is a layout variable"
    "type e = .. type e += A of { f : int }";
  check "an exception field whose layout is a layout variable"
    "exception E of { f : int }"
