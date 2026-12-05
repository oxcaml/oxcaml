(* [Ctype.constrain_decl_jkind] on a declaration without a manifest: the type
   checker only calls it on [with type] constraints of package types, which
   always have one. *)

open Ctype_test_util

let env = typecheck {|
type t
|}

let constrain annotation =
  match
    Ctype.constrain_decl_jkind env (decl env "t")
      (Jkind.disallow_right (annot env annotation))
  with
  | Ok () -> "ok"
  | Error _ -> "error"

let () =
  (* An abstract type has kind [value], and nothing else can be learned about
     it. *)
  Printf.printf "abstract t : value: %s\n" (constrain "value");
  Printf.printf "abstract t : float64: %s\n" (constrain "float64")
