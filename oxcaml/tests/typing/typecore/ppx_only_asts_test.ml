(* Type checking of ASTs that the parser never produces but a ppx can. *)

open Parsetree
module H = Ast_helper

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

(* Rewrites [items] with a mapper built from the default one. *)
let map items f =
  let (m : Ast_mapper.mapper) = f Ast_mapper.default_mapper in
  m.structure m items

(* [type t = [ ]] *)
let empty_polyvar =
  H.Str.type_ Asttypes.Recursive
    [ H.Type.mk
        ~manifest:(H.Typ.variant [] Asttypes.Closed None)
        (Location.mknoloc "t") ]

(* [function] with no cases *)
let empty_function =
  H.Exp.function_ []
    { mode_annotations = [];
      ret_mode_annotations = [];
      ret_type_constraint = None
    }
    (Pfunction_cases ([], Location.none, []))

let ghost loc = { loc with Location.loc_ghost = true }

(* Makes the locations of all expressions ghost, as in generated code. *)
let all_ghost (m : Ast_mapper.mapper) =
  { m with
    expr =
      (fun self e ->
        let e = m.expr self e in
        { e with pexp_loc = ghost e.pexp_loc })
  }

let () =
  (* A pattern [#t] must name a type with at least one tag. *)
  check "empty polymorphic variant pattern"
    (empty_polyvar :: parse "let f = function #t -> ()");
  (* A function without cases accepts no argument, so it has any function
     type. *)
  check "function without cases"
    [ H.Str.value Asttypes.Nonrecursive
        [H.Vb.mk (H.Pat.var (Location.mknoloc "f")) empty_function] ];
  check "recursive function without cases"
    [ H.Str.value Asttypes.Recursive
        [H.Vb.mk (H.Pat.var (Location.mknoloc "f")) empty_function] ];
  (* Upstream's parser represents [let f : type a. t = e] with a constraint on
     the value binding listing the locally abstract types. *)
  check "value binding with locally abstract types"
    (map (parse "let f : a -> a = fun x -> x") (fun m ->
         { m with
           value_binding =
             (fun self vb ->
               let vb = m.value_binding self vb in
               match vb.pvb_constraint with
               | Some (Pvc_constraint { typ; _ }) ->
                 { vb with
                   pvb_constraint =
                     Some
                       (Pvc_constraint
                          { locally_abstract_univars = [Location.mknoloc "a"];
                            typ
                          })
                 }
               | _ -> vb)
         }));
  (* [Pexp_poly] outside of a method. Without an expected type, it stands for
     its body. *)
  check "polymorphic expression outside of a method"
    [ H.Str.value Asttypes.Nonrecursive
        [ H.Vb.mk
            (H.Pat.var (Location.mknoloc "x"))
            (H.Exp.poly (H.Exp.constant (H.Const.integer "1")) None) ] ];
  (* CR-someday: with an expected type that is not polymorphic, the type checker
     fails on an assertion. *)
  check "polymorphic expression with a monomorphic expected type"
    [ H.Str.value Asttypes.Nonrecursive
        [ H.Vb.mk
            (H.Pat.var (Location.mknoloc "x"))
            (H.Exp.constraint_
               (H.Exp.poly (H.Exp.constant (H.Const.integer "1")) None)
               (Some
                  (H.Typ.constr (Location.mknoloc (Longident.Lident "int")) []))
               []) ] ];
  (* CR-someday: a [let] without bindings in a class makes the type checker fail
     on an assertion. It should be rejected with an error, as such a [let] is in
     expressions. *)
  check "class let without bindings"
    (map (parse "class c = let x = 1 in object end") (fun m ->
         { m with
           class_expr =
             (fun self ce ->
               match ce.pcl_desc with
               | Pcl_let (r, _, body) ->
                 { ce with pcl_desc = Pcl_let (r, [], m.class_expr self body) }
               | _ -> m.class_expr self ce)
         }));
  (* CR-someday: a binding operator that is an instance variable makes the type
     checker fail. It should be rejected with an error. *)
  check "binding operator named as an instance variable"
    (map
       (parse
          "class c = object val letstar = fun x f -> f x method m = let* y = 1 \
           in y end") (fun m ->
         { m with
           class_field =
             (fun self cf ->
               let cf = m.class_field self cf in
               match cf.pcf_desc with
               | Pcf_val ({ txt = "letstar"; loc }, mut, kind) ->
                 { cf with
                   pcf_desc = Pcf_val ({ txt = "let*"; loc }, mut, kind)
                 }
               | _ -> cf)
         }));
  (* CR-someday: a default value for a parameter that is not optional makes the
     type checker fail. It should be rejected with an error. *)
  check "default value of a non-optional parameter"
    (map (parse "let f ?(x = 1) () = x") (fun m ->
         { m with
           expr =
             (fun self e ->
               let e = m.expr self e in
               match e.pexp_desc with
               | Pexp_function (params, c, body) ->
                 let params =
                   List.map
                     (fun p ->
                       match p.pparam_desc with
                       | Pparam_val (Optional _, (Some _ as d), pat) ->
                         { p with pparam_desc = Pparam_val (Nolabel, d, pat) }
                       | _ -> p)
                     params
                 in
                 { e with pexp_desc = Pexp_function (params, c, body) }
               | _ -> e)
         }));
  (* The reason why a type is expected is not shown for errors in generated
     code, unless it comes from an [@error_message] attribute. *)
  check "error in generated code" (map (parse "let _ = if 1 then ()") all_ghost);
  check "error in generated code, with an error message attribute"
    (map
       (parse "let _ = if ((1 : bool) [@error_message \"custom\"]) then ()")
       all_ghost)
