(* Undoing the last [open] of an environment, and forgetting the persistent
   structures that haven't been loaded, whatever was added to the environment
   since. *)

open Env_test_util

let foo = Ident.create_persistent "Foo"

let bar = Ident.create_persistent "Bar"

(* An environment with every kind of binding, ending with an [open]. *)
let opened =
  typecheck
    {|
module Foo = struct end
let x = 1
type t = A
type exn += E
module M = struct end
module type S = sig end
class c = object end
class type ct = object end
kind_ k
open M
|}

(* What was added since the [open], including the persistent structures [Foo]
   (which shadows the local module [Foo]) and [Bar] (neither of which can be
   loaded), and things that aren't bound. *)
let env =
  let env = Env.add_persistent_structure foo opened in
  let env = Env.add_persistent_structure bar env in
  let env = Env.enter_unbound_value "u" Val_unbound_self env in
  let env =
    Env.enter_unbound_module "U"
      (Mod_unbound_illegal_recursion { container = None; unbound = "U" })
      env
  in
  let arg = Ident.create_local "Arg" in
  Env.add_module ~arg:true arg Mp_present (Mty_signature []) env

(* What [Foo] is: the persistent structure can't be loaded. *)
let describe_foo env =
  outcome
    (fun () -> module_path env "Foo")
    (function
      | Path.Pident id when not (Ident.is_global id) -> "the local module"
      | _ -> "another module")

let () =
  Printf.printf "Foo: %s\n" (describe_foo env);
  let kept = Env.filter_non_loaded_persistent (Ident.same bar) env in
  Printf.printf "Foo, once the persistent one is forgotten: %s\n"
    (describe_foo kept);
  Printf.printf "Bar, x bound after forgetting Foo: %b, %b\n"
    (Env.bound_module "Bar" kept)
    (Env.bound_value "x" kept);
  (* Folding over the modules skips the unbound ones. *)
  Printf.printf "modules: %s\n"
    (Env.fold_modules (fun name _ _ acc -> name :: acc) None env []
    |> List.filter (fun n -> n = "M" || n = "U" || n = "Arg")
    |> List.sort String.compare |> String.concat " ")

(* Only the last open can be undone, and only if nothing has locked the
   environment since. *)
let () =
  let m = module_path env "M" in
  let undo what p env =
    Printf.printf "undo the open of %s: %s\n" what
      (outcome
         (fun () -> Env.remove_last_open p env)
         (function None -> "not the last open" | Some _ -> "undone"))
  in
  undo "M" m (Env.enter_unbound_value "u" Val_unbound_self opened);
  undo "M, after adding Foo and more definitions" m
    (typecheck
       ~env:(Env.add_persistent_structure foo opened)
       {|
let y = 1
module type T = sig end
class d = object end
class type dt = object end
|});
  undo "Foo" (Pident foo) opened;
  undo "M in an environment without opens" m (Lazy.force Env.initial);
  undo "M under a region lock" m (Env.add_region_lock opened);
  undo "M after copying the types" m (Env.make_copy_of_types opened opened)
