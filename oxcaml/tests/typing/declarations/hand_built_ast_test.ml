(* Type-checking parse trees that the parser doesn't produce, and that
   [Ast_invariants] doesn't reject, as ppx rewriters can: each case parses a
   program, rewrites its parse tree, and prints the signature that the type
   checker infers, or the error that it reports. *)

open Parsetree

let () = ignore Printtyp.type_expr

let print_outcome f =
  Format.printf "@?";
  (match f () with
  | sg -> Format.printf "%a@." Printtyp.signature sg
  | exception Misc.Fatal_error -> Format.printf "Fatal error@."
  | exception exn -> (
    match Location.error_of_exn exn with
    | Some (`Ok err) -> Format.printf "%a@." Location.print_report err
    | Some `Already_displayed | None ->
      Format.printf "Exception %s@." (Printexc.to_string exn)));
  Format.printf "@?"

(* Type-check [src], with its parse tree rewritten by [mapper]. *)
let check name src mapper =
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

let default = Ast_mapper.default_mapper

let () =
  check "[@@unboxed] on a constructor with an empty inline record"
    "type t = A of { x : int } [@@unboxed]"
    { default with
      constructor_declaration =
        (fun m cd ->
          default.constructor_declaration m
            { cd with pcd_args = Pcstr_record [] })
    }

(* CR-someday: the type checker fails instead of reporting errors on a [with]
   constraint without a manifest. *)
let () =
  check "type constraint without a manifest"
    "module type S = sig type t end with type t = int"
    { default with
      with_constraint =
        (fun m c ->
          match default.with_constraint m c with
          | Pwith_type (lid, decl) ->
            Pwith_type (lid, { decl with ptype_manifest = None })
          | c -> c)
    }

let () =
  check "kind constraint without a manifest"
    "module type S = sig kind_ k end with kind_ k = value"
    { default with
      with_constraint =
        (fun m c ->
          match default.with_constraint m c with
          | Pwith_jkind (lid, decl) ->
            Pwith_jkind (lid, { decl with pjkind_manifest = None })
          | c -> c)
    }

(* Empty groups of declarations are allowed. *)
let structure_item f =
  { default with
    structure_item =
      (fun m item ->
        let item = default.structure_item m item in
        { item with pstr_desc = f item.pstr_desc })
  }

let signature_item f =
  { default with
    signature_item =
      (fun m item ->
        let item = default.signature_item m item in
        { item with psig_desc = f item.psig_desc })
  }

let () =
  check "empty group of recursive modules" "module rec M : sig end = struct end"
    (structure_item (function Pstr_recmodule _ -> Pstr_recmodule [] | d -> d));
  check "empty group of types" "type t = int"
    (structure_item (function
      | Pstr_type (rf, _) -> Pstr_type (rf, [])
      | d -> d));
  (* CR-someday: the type checker fails on an empty group of classes. *)
  check "empty group of classes" "class c = object end"
    (structure_item (function Pstr_class _ -> Pstr_class [] | d -> d));
  check "empty type extension" "type e = .. type e += A"
    (structure_item (function
      | Pstr_typext ext -> Pstr_typext { ext with ptyext_constructors = [] }
      | d -> d));
  check "empty groups in a signature"
    "module type S = sig type t = int module rec N : sig end end"
    (signature_item (function
      | Psig_type (rf, _) -> Psig_type (rf, [])
      | Psig_recmodule _ -> Psig_recmodule []
      | d -> d));
  check "empty group of types in the signature of a recursive module"
    "module rec M : sig type t = int end = M"
    (signature_item (function
      | Psig_type (rf, _) -> Psig_type (rf, [])
      | d -> d))

let () =
  check "method body without a polymorphic type annotation"
    "class c = object method m = 1 end"
    { default with
      class_field =
        (fun m cf ->
          match (default.class_field m cf).pcf_desc with
          | Pcf_method
              (lab, priv, Cfk_concrete (o, { pexp_desc = Pexp_poly (e, None) }))
            ->
            { cf with pcf_desc = Pcf_method (lab, priv, Cfk_concrete (o, e)) }
          | _ -> cf)
    }

(* CR-someday: the type checker fails instead of reporting an error on a default
   value for a labelled argument. *)
let () =
  check "default value for a labelled argument of a class"
    "class c ?(x = 1) () = object method m = x end"
    { default with
      class_expr =
        (fun m ce ->
          match (default.class_expr m ce).pcl_desc with
          | Pcl_fun (Optional l, (Some _ as def), p, body) ->
            { ce with pcl_desc = Pcl_fun (Labelled l, def, p, body) }
          | d -> { ce with pcl_desc = d })
    }
