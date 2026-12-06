(* Queries on environments that the compiler only makes from other tools (the
   toplevel, short-paths, the occurrence index), or on environments that it
   never builds itself. *)

open Env_test_util

let loc = Location.none

let env =
  typecheck
    {|
let x = 1
exception E
module type S = sig end
class c = object end
class type ct = object end
kind_ k = value
module A = struct type t end
module Al = A
module Fn (X : sig end) = struct type t end
|}

let case what f show = Printf.printf "%s: %s\n" what (outcome f show)

(* The shapes of the things the environment binds, by namespace. *)
let () =
  let shape what namespace p =
    Printf.printf "shape of %s: %s\n" what
      (match Env.shape_of_path_opt ~namespace env p with
      | None -> "none"
      | Some _ -> "some")
  in
  let exn_path =
    match (Env.find_constructor_by_name (lid "E") env).cstr_tag with
    | Extension p -> p
    | _ -> assert false
  in
  shape "x" Value (value_path env "x");
  shape "an unbound value" Value (Pident (Ident.create_local "nowhere"));
  shape "E" Extension_constructor exn_path;
  shape "None" Constructor (Pident Predef.ident_none);
  shape "S" Module_type (fst (Env.find_modtype_by_name_lazy (lid "S") env));
  shape "c" Class (fst (Env.find_class_by_name (lid "c") env));
  shape "ct" Class_type (fst (Env.find_cltype_by_name (lid "ct") env));
  shape "k" Jkind (fst (Env.find_jkind_by_name (lid "k") env));
  (* Only extension constructors have addresses of their own. *)
  case "address of E"
    (fun () -> Env.find_constructor_address ~loc:Location.none exn_path env)
    found;
  case "address of None"
    (fun () ->
      Env.find_constructor_address ~loc:Location.none (Pident Predef.ident_none)
        env)
    found

(* The identifiers that one environment binds and another doesn't, including
   extension constructors. *)
let () =
  let ext =
    let lexbuf = Lexing.from_string "exception E3" in
    let str = Parse.implementation lexbuf in
    match Typemod.type_structure env str with
    | _, [Sig_typext (_, ext, _, _)], _, _, _, _ -> ext
    | _ -> assert false
  in
  let id, env' =
    Env.enter_extension ~scope:(Ctype.create_scope ()) ~rebind:false "E2" ext
      env
  in
  Printf.printf "new in the extended environment: %s\n"
    (Env.diff env env' |> List.map Ident.name |> String.concat " ");
  Printf.printf "E2 is tagged with its own identifier: %b\n"
    (Path.same
       (match (Env.find_ident_constructor id env').cstr_tag with
       | Extension p -> p
       | _ -> assert false)
       (Pident id))

(* Iterating over the types of the environment, for short-paths: aliases are
   followed if they can be, and the bodies of functors aren't visited. *)
let () =
  let env =
    Env.enter_unbound_module "U"
      (Mod_unbound_illegal_recursion { container = None; unbound = "U" })
      env
  in
  let env =
    Env.add_module
      (Ident.create_local "Dangling")
      Mp_present
      (Mty_alias (Pident (Ident.create_local "Nowhere")))
      env
  in
  let types = ref [] in
  let rec run = function
    | [] -> ()
    | conts -> run (List.map snd (Env.run_iter_cont conts))
  in
  run [Env.iter_types (fun p _ -> types := Path.name p :: !types) env];
  Printf.printf "types: %s\n"
    (!types
    |> List.filter (fun p -> String.contains p '.')
    |> List.sort_uniq String.compare
    |> String.concat " ")

(* A module that can't be looked up by name, either because it is the current
   compilation unit or because it has no interface, isn't bound; one whose
   interface can be loaded is. *)
let save ?kind name =
  let cu = Compilation_unit.of_string name in
  let kind =
    match kind with
    | Some kind -> kind
    | None -> Cmi_format.Normal { cmi_impl = cu; cmi_arg_signature = None }
  in
  ignore
    (Env.save_signature ~alerts:Misc.Stdlib.String.Map.empty
       ([], Mode.Staticity.Dynamic)
       (Compilation_unit.name cu) kind
       (Unit_info.cmi
          (Unit_info.make_dummy ~input_name:(String.uncapitalize_ascii name) cu)));
  cu

let () =
  let _ = save "Env_queries_saved" in
  let current = save "Env_queries_current" in
  Load_path.add_dir { visibility = Visible; cmx_guaranteed = false } ".";
  Env.set_current_unit
    (Unit_info.make_dummy ~input_name:"env_queries_current" current);
  List.iter
    (fun name ->
      Printf.printf "%s is bound: %b\n" name (Env.bound_module name env))
    ["A"; "Env_queries_saved"; "Env_queries_current"; "Env_queries_missing"]

(* The paths of applications of functors. *)
let () =
  let app =
    Longident.Lapply (Location.mknoloc (lid "Fn"), Location.mknoloc (lid "A"))
  in
  case "module path Fn(A)"
    (fun () -> Env.lookup_module_path ~loc ~load:true app env)
    (fun (p, (_, locks)) ->
      Printf.sprintf "%s, %s locks" (Path.name p)
        (if Env.locks_is_empty locks then "no" else "some"))

(* Looking up a module without using it doesn't mark it as used. *)
let () =
  case "module A, not used"
    (fun () -> Env.lookup_module ~use:false ~loc (lid "A") env)
    (fun (p, _, _) -> Path.name p)

(* Values that aren't bound because the definition they're in is missing a
   [rec]: the error suggests adding it unless either location is ghost. *)
let () =
  let ghost = Location.none in
  let real =
    let pos = { Lexing.dummy_pos with pos_fname = "test.ml"; pos_lnum = 1 } in
    { Location.loc_start = pos; loc_end = pos; loc_ghost = false }
  in
  let hint what ~def ~use =
    let env =
      Env.enter_unbound_value "f" (Val_unbound_ghost_recursive def) env
    in
    Printf.printf "unbound f, %s: %s\n" what
      (match Env.lookup_value ~loc:use (lid "f") env with
      | _ -> "bound"
      | exception
          Env.Error.In_context
            (Lookup_error (_, _, Unbound_value (_, Missing_rec _))) ->
        "missing rec"
      | exception
          Env.Error.In_context (Lookup_error (_, _, Unbound_value (_, No_hint)))
        ->
        "no hint")
  in
  hint "neither ghost" ~def:real ~use:real;
  hint "ghost use" ~def:real ~use:ghost;
  hint "ghost definition" ~def:ghost ~use:real

(* Values of the environment are visible in quotations only if they're marked as
   persistent in quotations, as the toplevel does with
   [#mark_persistent_in_quotations]. *)
let () =
  let in_quote env =
    match Env.lookup_value ~loc (lid "x") (Env.enter_quote env) with
    | _ -> "visible"
    | exception Env.Error.In_context (Lookup_error (_, _, Incompatible_stage _))
      ->
      "from another stage"
  in
  Printf.printf "x in a quotation: %s\n" (in_quote env);
  Printf.printf "x in a quotation, once marked persistent: %s\n"
    (in_quote
       (Env.mark_persistent_in_quotations ~scope:Ident.highest_scope env))

(* Without parameters, nothing is bound to a runtime parameter. *)
let () =
  Printf.printf "x is bound to a runtime parameter: %b\n"
    (Env.is_bound_to_runtime_parameter (ident_of (value_path env "x")))

(* Assigning to a mutable variable without using it doesn't mark it as
   mutated. *)
let () =
  let _, vd = Env.find_value_by_name (lid "x") env in
  let sort =
    match vd.val_kind with
    | Val_reg (Representable sort) -> sort
    | _ -> assert false
  in
  let m0 =
    Mode.With_regionality.Comonadic.newvar (Ctype.get_current_level ())
  in
  let id = Ident.create_local "m" in
  let env =
    Env.add_value ~mode:Mode.With_regionality.legacy id
      { vd with val_kind = Val_mut (m0, sort) }
      env
  in
  case "assigning m, not used"
    (fun () -> Env.lookup_settable_variable ~use:false ~loc "m" env)
    (function
      | Env.Mutable_variable (id', _, _, _) ->
        if Ident.same id id' then "m" else "another variable"
      | Env.Instance_variable _ -> "an instance variable")

(* A loaded interface that wasn't compiled as a parameter can't be declared as
   one afterwards; and a missing one stays missing, until the toplevel forgets
   what it has looked up.

   CR-someday: the error says that the module is a parameter that isn't declared
   as one, which is the error for the opposite mistake. *)
let () =
  let saved = Global_module.Name.create_no_args "Env_queries_saved" in
  Printf.printf "Env_queries_saved is an imported parameter: %b\n"
    (Env.is_imported_parameter saved);
  Format.print_flush ();
  (match
     Env.register_parameter
       (Global_module.Parameter_name.of_string "Env_queries_saved")
   with
  | () -> print_endline "registered Env_queries_saved as a parameter"
  | exception Persistent_env.Error err ->
    Format.printf "@[%a@]@." Persistent_env.report_error err);
  Printf.printf "Env_queries_missing is bound, again: %b\n"
    (Env.bound_module "Env_queries_missing" env);
  Env.reset_cache_toplevel ();
  Printf.printf "Env_queries_saved is bound after resetting the cache: %b\n"
    (Env.bound_module "Env_queries_saved" env)

(* An interface compiled as a parameter isn't bound by name, whether or not it
   has been declared as a parameter, but it can be declared as one once it has
   been looked up. *)
let () =
  ignore
    (save ~kind:Cmi_format.Parameter "Env_queries_param" : Compilation_unit.t);
  Format.print_flush ();
  (match Env.bound_module "Env_queries_param" env with
  | b -> Printf.printf "Env_queries_param is bound: %b\n" b
  | exception Persistent_env.Error err ->
    Format.printf "@[%a@]@." Persistent_env.report_error err);
  Env.register_parameter
    (Global_module.Parameter_name.of_string "Env_queries_param");
  Printf.printf "Env_queries_param is bound once declared: %b\n"
    (Env.bound_module "Env_queries_param" env)

(* A compiled interface that can't be written isn't left behind. *)
let () =
  let cu = Compilation_unit.of_string "Env_queries_unwritable" in
  Printf.printf "saving in a missing directory: %s\n"
    (match
       Env.save_signature ~alerts:Misc.Stdlib.String.Map.empty
         ([], Mode.Staticity.Dynamic)
         (Compilation_unit.name cu)
         (Cmi_format.Normal { cmi_impl = cu; cmi_arg_signature = None })
         (Unit_info.cmi
            (Unit_info.make_dummy
               ~input_name:"missing_dir/env_queries_unwritable" cu))
     with
    | _ -> "saved"
    | exception Sys_error _ -> "system error")
