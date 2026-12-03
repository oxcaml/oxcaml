(* Entering classes, class types and implicit kinds by name binds them, and
   clearing the implicit kinds forgets them. *)

open Env_test_util

let env =
  typecheck {|
class c = object end
class type ct = object end
|}

let () =
  let _, cl = Env.find_class_by_name (lid "c") env in
  let _, clty = Env.find_cltype_by_name (lid "ct") env in
  let _, env' = Env.enter_class ~scope:0 "d" cl env in
  let _, env' = Env.enter_cltype ~scope:0 "dt" clty env' in
  Printf.printf "class d bound: %b, class type dt bound: %b\n"
    (Env.bound_class "d" env') (Env.bound_cltype "dt" env');
  let with_a =
    Env.add_implicit_jkind ~loc:Location.none "a"
      (Jkind.Builtin.any ~why:Dummy_jkind)
      env
  in
  Printf.printf "implicit kind of 'a: %b, after clearing: %b\n"
    (Option.is_some (Env.find_implicit_jkind "a" with_a))
    (Option.is_some
       (Env.find_implicit_jkind "a" (Env.clear_implicit_jkinds with_a)));
  (* Marking a value that isn't a mutable variable as mutated does
     nothing. *)
  Env.mark_value_mutated Types.Uid.internal_not_actually_unique;
  print_endline "marked a value that isn't a mutable variable as mutated"
