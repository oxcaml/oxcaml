(* Type-checking parse trees where the result of a functor is a module alias,
   which the parser doesn't allow, as ppx rewriters can produce: each case
   parses a program, replaces the result of the functor [F] in the module type
   [S] with an alias to a module that is missing ([-no-alias-deps]), and prints
   the signature that the type checker infers, or the error that it reports. *)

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

let alias = Ast_helper.Mty.alias (Location.mknoloc (Longident.Lident "Missing"))

let mapper =
  let default = Ast_mapper.default_mapper in
  { default with
    signature_item =
      (fun m item ->
        let item = default.signature_item m item in
        match item.psig_desc with
        | Psig_module ({ pmd_name = { txt = Some "F"; _ }; _ } as md) ->
          let rec replace_result mty =
            match mty.pmty_desc with
            | Pmty_functor (param, res, mres) ->
              { mty with
                pmty_desc = Pmty_functor (param, replace_result res, mres)
              }
            | _ -> alias
          in
          { item with
            psig_desc =
              Psig_module { md with pmd_type = replace_result md.pmd_type }
          }
        | _ -> item)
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

let s = "module type S = sig module F (X : sig end) : sig end end "

let () =
  Clflags.no_alias_deps := true;
  check "the module type" s;
  check "including the result of the functor"
    (s ^ "module G (Y : S) = struct include Y.F (struct end) end");
  check "opening the result of the functor"
    (s ^ "module G (Y : S) = struct open Y.F (struct end) end");
  check "applying the result of the functor"
    (s
   ^ "module G (Y : S) = struct module M = Y.F (struct end) (struct end) end");
  Language_extension.enable Include_functor ();
  check "including the result of the functor as a functor"
    (s ^ "module G (Y : S) = struct include functor Y.F (struct end) end")
