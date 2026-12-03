(* Translation of type expressions that the parser never produces but a ppx can,
   and of a type that makes the type checker fail on an assertion. *)

open Parsetree

let () = Clflags.color := Some Misc.Color.Never

let check name items =
  Printf.printf "== %s\n%!" name;
  let env = Lazy.force Env.initial in
  (match Typemod.type_structure env items with
  | _, sg, _, _, _, _ -> Format.printf "%a@." Printtyp.signature sg
  | exception Assert_failure _ -> print_endline "Assertion failure"
  | exception Misc.Fatal_error -> print_endline "Fatal error"
  | exception exn -> Location.report_exception Format.std_formatter exn);
  Format.print_flush ()

let parse src = Parse.implementation (Lexing.from_string src)

let map items f =
  let (m : Ast_mapper.mapper) = f Ast_mapper.default_mapper in
  m.structure m items

let int = Ast_helper.Typ.constr (Location.mknoloc (Longident.Lident "int")) []

let () =
  (* CR-someday: a type parameter that is not a variable makes the type checker
     fail. It should be rejected with an error. *)
  check "type parameter that is not a variable"
    (map (parse "type 'a t = int") (fun m ->
         { m with
           type_declaration =
             (fun self td ->
               let td = m.type_declaration self td in
               { td with
                 ptype_params = List.map (fun (_, v) -> int, v) td.ptype_params
               })
         }));
  (* CR-someday: a class type path that is a functor application makes the
     lookup of the class type fail on an assertion. It should be rejected with
     an error. *)
  check "class type path that is a functor application"
    (map (parse "type t = #c") (fun m ->
         { m with
           typ =
             (fun self ty ->
               let ty = m.typ self ty in
               match ty.ptyp_desc with
               | Ptyp_class (lid, args) ->
                 { ty with
                   ptyp_desc =
                     Ptyp_class
                       ( { lid with
                           txt =
                             Longident.Lapply
                               ( Location.mknoloc (Longident.Lident "F"),
                                 Location.mknoloc (Longident.Lident "X") )
                         },
                         args )
                 }
               | _ -> ty)
         }));
  (* CR-someday: a class parameter that is not a variable makes the type checker
     fail on an assertion. It should be rejected with an error. *)
  check "class parameter that is not a variable"
    (map (parse "class ['a] c = object end") (fun m ->
         { m with
           class_declaration =
             (fun self cd ->
               let cd = m.class_declaration self cd in
               { cd with
                 pci_params = List.map (fun (_, v) -> int, v) cd.pci_params
               })
         }));
  (* CR-someday: inheriting [u] below, whose expansion has the absent tag [`B],
     in a variant type with a list of present tags makes the type checker fail
     on an assertion. The absent tag should be ignored. *)
  check "inheriting a variant type with an absent tag"
    (parse
       "type 'a t = 'a constraint 'a = [ `A ] type 'a u = ([< `A | `B ] as 'a) \
        t type 'b w = [< 'a u > `A ] as 'b")
