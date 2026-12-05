(* [Datarepr]'s descriptions of the constructors and labels of type
   declarations, on the inputs that the compiler doesn't pass. *)

open Types
open Types_test_util

let () =
  section "descriptions of declarations of other kinds";
  let _, env =
    typecheck "type r = { x : int } type u = #{ y : int } type v = A | B"
  in
  let decl name = find_type env name in
  let path name = Path.Pident (Ident.create_local name) in
  (* A declaration has the constructors and labels of its own kind only. *)
  Printf.printf "constructors of a record: %d\n"
    (List.length
       (Datarepr.constructors_of_type ~current_unit:None (path "r") (decl "r")));
  Printf.printf "labels of a variant: %d\n"
    (List.length (Datarepr.labels_of_type (path "v") (decl "v")));
  Printf.printf "unboxed labels of a record: %d\n"
    (List.length (Datarepr.unboxed_labels_of_type (path "r") (decl "r")))

let () =
  section "find_constr_by_tag";
  (* Extension constructors have no tag to find them by. *)
  let _, env = typecheck "type e = .. type e += A" in
  let a = Env.find_constructor_by_name (Longident.Lident "A") env in
  Printf.printf "extension constructor: %s\n"
    (match Datarepr.find_constr_by_tag ~constant:true 0 [(a, ()), ()] with
    | _ -> "found"
    | exception Datarepr.Constr_not_found -> "not found")

let () =
  section "find_variant_with_null_payload";
  (* Only constructors with at most one argument can be those of a variant with
     null. *)
  let _, env = typecheck "type t = A of int * int" in
  let cstrs =
    match (find_type env "t").type_kind with
    | Type_variant (cstrs, _, _) -> cstrs
    | _ -> assert false
  in
  Printf.printf "constructor with two arguments: %s\n"
    (outcome (fun () -> Datarepr.find_variant_with_null_payload cstrs))

(* Ported from Leo White (AI)'s later version of this test, for code that
   no other test reaches. *)
let () =
  section "find_constr_by_tag on Null";
  (* [Null] is the constant constructor of tag -1 of ['a or_null]: there is no
     non-constant constructor of that tag. *)
  let _, env = typecheck "type t = int or_null" in
  let path, decl =
    Env.find_type_by_name (Longident.Lident "or_null") env
  in
  let cstrs =
    List.map
      (fun (_, c) -> ((c, ()), ()))
      (Datarepr.constructors_of_type ~current_unit:None path decl)
  in
  let find ~constant =
    match Datarepr.find_constr_by_tag ~constant (-1) cstrs with
    | c -> c.cstr_name
    | exception Datarepr.Constr_not_found -> "not found"
  in
  Printf.printf "constant, tag -1: %s\n" (find ~constant:true);
  Printf.printf "non-constant, tag -1: %s\n" (find ~constant:false)
