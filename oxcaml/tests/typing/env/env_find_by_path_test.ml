(* Looking up things in the environment by path: paths through functors (or
   applications of structures), applications where only module paths may have
   them, and the extra paths of inline record types, find the things they lead
   to, or raise [Not_found] when they don't lead anywhere. *)

open Env_test_util

let env =
  typecheck
    {|
module M = struct
  type t = A of { x : int } | B
  type r = { f : int }
  module N = struct end
  class c = object end
  class type ct = object end
  exception Ex
end
module F (X : sig end) = struct type t end
let v = 1
|}

let m = module_path env "M"

let f = module_path env "F"

let m_t = Path.Pdot (m, "t")

let f_m = Path.Papply (f, m)

let m_m = Path.Papply (m, m)

let case what f = Printf.printf "%s: %s\n" what (outcome f found)

let () =
  case "type F.t" (fun () -> Env.find_type (Pdot (f, "t")) env);
  case "type of the inline record of M.A" (fun () ->
      Env.find_type (Pextra_ty (m_t, Pcstr_ty "A")) env);
  (* Only inline records have types: [B] has no arguments. *)
  case "type of the inline record of M.B" (fun () ->
      Env.find_type (Pextra_ty (m_t, Pcstr_ty "B")) env);
  case "type of the inline record of M.r.f" (fun () ->
      Env.find_type (Pextra_ty (Pdot (m, "r"), Pcstr_ty "f")) env);
  (* [M.A] is a constructor, but not an extension constructor. *)
  case "type of the inline record of extension M.A" (fun () ->
      Env.find_type (Pextra_ty (Pdot (m, "A"), Pext_ty)) env);
  case "type of the inline record of extension F(M)" (fun () ->
      Env.find_type (Pextra_ty (f_m, Pext_ty)) env);
  case "type F(M)" (fun () -> Env.find_type f_m env);
  case "module F(M)" (fun () -> Env.find_module f_m env);
  case "lazy module F(M)" (fun () -> Env.find_module_lazy f_m env);
  case "module M(M)" (fun () -> Env.find_module m_m env);
  case "module M.t#" (fun () ->
      Env.find_module (Pextra_ty (m, Punboxed_ty)) env);
  case "lazy module M.t#" (fun () ->
      Env.find_module_lazy (Pextra_ty (m, Punboxed_ty)) env);
  case "type M.t#.u" (fun () ->
      Env.find_type (Pdot (Pextra_ty (m, Punboxed_ty), "u")) env);
  case "value F(M)" (fun () -> Env.find_value f_m env);
  case "module type F(M)" (fun () -> Env.find_modtype f_m env);
  case "class F(M)" (fun () -> Env.find_class f_m env);
  case "class type M.ct" (fun () -> Env.find_cltype (Pdot (m, "ct")) env);
  case "class type F(M)" (fun () -> Env.find_cltype f_m env);
  case "kind F(M)" (fun () -> Env.find_jkind f_m env);
  case "hash type M.ct" (fun () -> Env.find_hash_type (Pdot (m, "ct")) env);
  case "hash type F(M)" (fun () -> Env.find_hash_type f_m env);
  case "address of module F(M)" (fun () ->
      Env.find_module_address ~loc:Location.none f_m env);
  case "address of constructor M.A" (fun () ->
      Env.find_constructor_address ~loc:Location.none (Pdot (m, "A")) env);
  case "address of constructor M.Ex" (fun () ->
      Env.find_constructor_address ~loc:Location.none (Pdot (m, "Ex")) env);
  case "address of constructor F(M)" (fun () ->
      Env.find_constructor_address ~loc:Location.none f_m env)

(* Only paths to types can have extra parts, and only module paths can have
   applications. *)
let () =
  case "normalizing module M.t#" (fun () ->
      Env.normalize_module_path None env (Pextra_ty (m, Punboxed_ty)));
  case "normalizing type F(M)" (fun () -> Env.normalize_type_path None env f_m)

(* A global identifier can only name a persistent structure. *)
let () =
  case "persistent structure x" (fun () ->
      Env.add_persistent_structure (Ident.create_local "x") env)

(* [find_value_no_locks_exn] finds values through opened modules and copied
   types, but fails when there are locks on the way. *)
let () =
  let v = ident_of (value_path env "v") in
  let opened = typecheck ~env "open M" in
  case "v without locks" (fun () -> Env.find_value_no_locks_exn v env);
  case "v under an open" (fun () -> Env.find_value_no_locks_exn v opened);
  case "v in a copy" (fun () ->
      Env.find_value_no_locks_exn v (Env.make_copy_of_types env env));
  case "v under a region lock" (fun () ->
      Env.find_value_no_locks_exn v (Env.add_region_lock env));
  case "unbound w" (fun () ->
      Env.find_value_no_locks_exn (Ident.create_local "w") env)
