(* Ported from Leo White (AI)'s tests that kill the mutants of typing/. *)

(* Undoing the last [open] of an environment, and forgetting the persistent
   structures that haven't been loaded, also update its summary, whatever kinds
   of bindings were added since: the environment rebuilt from the summary (as
   tools rebuild the environments saved in .cmt files) doesn't have them either,
   and has the bindings added since. *)

open Env_test_util

let env0 =
  typecheck
    {|
module Foo = struct let in_local_foo = 0 end
module M = struct let in_m = 0 end
type before = A
type v = B
module type S = sig end
class c = object end
class type ct = object end
kind_ k
|}

let rebuilt env =
  Envaux.reset_cache ~preserve_persistent_env:true;
  Envaux.env_from_summary ~allow_missing_modules:true (Env.summary env)
    Subst.identity

(* One binding of each kind that a summary records (but types and extension
   constructors), with fresh names. *)
let add_one_of_each ?(copy = true) env =
  let env =
    Env.add_value ~mode:Mode.With_regionality.legacy (Ident.create_local "v")
      (snd (Env.find_value_by_name (lid "M.in_m") env))
      env
  in
  let md_arg = Ident.create_local "Arg" in
  let env = Env.add_module ~arg:true md_arg Mp_present (Mty_signature []) env in
  let env =
    Env.add_modtype (Ident.create_local "S2")
      (Subst.Lazy.force_modtype_decl
         (snd (Env.find_modtype_by_name_lazy (lid "S") env)))
      env
  in
  let env =
    Env.add_class (Ident.create_local "c2")
      (snd (Env.find_class_by_name (lid "c") env))
      env
  in
  let env =
    Env.add_cltype (Ident.create_local "ct2")
      (snd (Env.find_cltype_by_name (lid "ct") env))
      env
  in
  let env = if copy then Env.make_copy_of_types env env else env in
  let env = Env.add_persistent_structure (Ident.create_persistent "Bar") env in
  let env = Env.enter_unbound_value "u" Val_unbound_self env in
  let env =
    Env.enter_unbound_module "U"
      (Mod_unbound_illegal_recursion { container = None; unbound = "U" })
      env
  in
  Env.add_jkind ~check:false (Ident.create_local "k2")
    (snd (Env.find_jkind_by_name (lid "k") env))
    env

let report what env =
  let env = rebuilt env in
  Printf.printf "%s, rebuilt from the summary:\n" what;
  Printf.printf "  in_m bound: %b, Foo.in_local_foo: %s\n"
    (Env.bound_value "in_m" env)
    (outcome
       (fun () -> Env.find_value_by_name (lid "Foo.in_local_foo") env)
       found);
  Printf.printf "  added since bound: %b\n"
    (List.for_all Fun.id
       [ Env.bound_value "v" env;
         Env.bound_module "Arg" env;
         Env.bound_modtype "S2" env;
         Env.bound_class "c2" env;
         Env.bound_cltype "ct2" env ])

let () =
  let m = module_path env0 "M" in
  let opened =
    (* A copy of the types can't be undone: it isn't added here. *)
    add_one_of_each ~copy:false (Env.open_signature_by_path m env0)
  in
  (* A type with constructors, added after the open. *)
  let v2 = Ident.create_local "v2" in
  let opened =
    Env.add_type ~check:false v2
      (snd (Env.find_type_by_name (lid "v") env0))
      opened
  in
  match Env.remove_last_open m opened with
  | None -> print_endline "the open of M can't be undone"
  | Some env ->
    report "after undoing the open of M" env;
    (* The constructors bound before the open, and after it, stay. *)
    let constructor_of s =
      outcome
        (fun () -> (Env.find_constructor_by_name (lid s) env).cstr_res)
        (fun ty ->
          match Types.get_desc ty with
          | Tconstr (p, _, _) -> Path.name p
          | _ -> "?")
    in
    Printf.printf "  constructor A of: %s, B of: %s\n" (constructor_of "A")
      (constructor_of "B")

let () =
  let foo = Ident.create_persistent "Foo" in
  let env = Env.add_persistent_structure foo env0 in
  let env = Env.open_signature_by_path (module_path env "M") env in
  let env = add_one_of_each env in
  report "after forgetting the persistent Foo"
    (Env.filter_non_loaded_persistent (fun _ -> false) env)
