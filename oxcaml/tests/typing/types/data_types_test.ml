(* Ported from Leo White (AI)'s later unit tests, for code that no other test
   reaches. *)

(* Equality of constructor descriptions: [equal_constr] holds of the
   descriptions of the same constructor, and [may_equal_constr] also of
   extension constructors that may be rebindings of each other, which have the
   same arity. *)

open Types_test_util

let () =
  section "equal_constr and may_equal_constr";
  let _, env =
    typecheck
      "type v = A | B | C of int | D of int type e = .. type e += E | F | G of \
       int | H of int * int"
  in
  let c name = Env.find_constructor_by_name (Longident.Lident name) env in
  List.iter
    (fun (n1, n2) ->
      Printf.printf "%s, %s: equal %b, may be equal %b\n" n1 n2
        (Data_types.equal_constr (c n1) (c n2))
        (Data_types.may_equal_constr (c n1) (c n2)))
    [ "A", "A";
      "A", "B";
      "C", "D";
      "A", "C";
      "E", "E";
      "E", "F";
      "G", "E";
      "E", "G";
      "G", "H" ]

(* [lbl_res_type_path]: the type constructor of a label's record type. *)
let () =
  section "lbl_res_type_path";
  let _, env =
    typecheck
      "type 'a r = { x : 'a } module M = struct type s = { y : int } end"
  in
  let path name =
    let lid = Parse.longident (Lexing.from_string name) in
    Path.name
      (Data_types.lbl_res_type_path (Env.find_label_by_name Legacy lid env))
  in
  Printf.printf "x: %s, M.y: %s\n" (path "x") (path "M.y")
