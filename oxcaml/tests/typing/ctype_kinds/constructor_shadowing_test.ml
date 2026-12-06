(* [Env.same_constr] (implemented by [Ctype.same_constr]) decides whether a
   shadowed constructor or label belongs to the same type as the one shadowing
   it. Their result types are always type constructors; here it is asked about
   other types. *)

open Ctype_test_util

let env = typecheck {|
type t = int
type f = int -> int
|}

let same name1 ty1 name2 ty2 =
  Printf.printf "same_constr %s %s: %b\n" name1 name2
    (!Env.same_constr env ty1 ty2)

let () =
  (* [t] expands to [int]. *)
  same "int" Predef.type_int "t" (constr env "t");
  (* [f] expands to an arrow, which is not a type constructor, even compared
     with itself. *)
  same "int" Predef.type_int "f" (constr env "f");
  same "f" (constr env "f") "f" (constr env "f")
