(* Reducing module types: a module type name reduces to its definition, an
   alias (when aliases are reduced) to the type of the module it refers to,
   and a signature doesn't reduce. A module type needs no code if it only
   declares types. *)

open Env_test_util

let env =
  typecheck
    {|
module type S = sig type t end
module M = struct type t = int end
module V = struct let x = 1 end
|}

let modtype_path name = fst (Env.find_modtype_by_name_lazy (lid name) env)

let module_type name = (Env.find_module (module_path env name) env).md_type

let reduced = function
  | None -> "none"
  | Some (Types.Mty_signature _) -> "a signature"
  | Some _ -> "something else"

let () =
  Printf.printf "reduce S: %s\n"
    (reduced (Mtype.reduce env (Mty_ident (modtype_path "S"))));
  Printf.printf "reduce sig end: %s\n"
    (reduced (Mtype.reduce env (Mty_signature [])));
  Printf.printf "reduce alias to M: %s\n"
    (reduced
       (Mtype.reduce_alias_lazy env
          (Subst.Lazy.of_modtype (Mty_alias (module_path env "M")))
       |> Option.map Subst.Lazy.force_modtype));
  Printf.printf "no code needed: M %b, V %b\n"
    (Mtype.no_code_needed env (module_type "M"))
    (Mtype.no_code_needed env (module_type "V"))
