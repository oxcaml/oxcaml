(* [Ctype.prim_params_yielding] for a primitive whose type has fewer arrows than
   its arity: the type checker only asks with the primitive's own type, which
   has as many arrows as its arity. *)

open Ctype_test_util

let env = typecheck {|
type one_arrow = int @ unyielding -> int
|}

let yielding ty ~arity =
  Format_doc.asprintf "%a" Mode.Yielding.Const.print
    (Mode.Yielding.zap_to_floor_exn (Ctype.prim_params_yielding env ty ~arity))

let () =
  (* With one parameter, the yielding mode is that of the parameter. *)
  Printf.printf "arity 1: %s\n" (yielding (manifest env "one_arrow") ~arity:1);
  (* The interface specifies [Yielding.max] when there are fewer arrows than
     parameters. *)
  Printf.printf "arity 2: %s\n" (yielding (manifest env "one_arrow") ~arity:2)
