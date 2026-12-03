(* Ported from Leo White (AI)'s later unit tests, for code that no other test
   reaches. *)

(* Whether module types, classes and class types are bound; a label looked up
   with [use] is used; the error for a missing interface names the units that
   refer to it, as inline code. *)

open Env_test_util

let () =
  Clflags.color := Some Misc.Color.Never;
  let open Misc.Style in
  set_styles
    { (get_styles ()) with
      inline_code = { ansi = []; text_open = {|"|}; text_close = {|"|} }
    };
  setup (Some Misc.Color.Never)

let delayed = ref []

let () = Env.add_delayed_check_forward := fun f -> delayed := f :: !delayed

let env =
  typecheck
    {|
module type S = sig end
class c = object end
class type ct = object end
type r = { f : int }
|}

let () =
  List.iter
    (fun (what, bound) ->
      Printf.printf "%s: %b %b\n" what (bound what env) (bound "Nope" env))
    ["S", Env.bound_modtype; "c", Env.bound_class; "ct", Env.bound_cltype]

let () =
  ignore (Warnings.parse_options false "+69" : _ option);
  List.iter
    (fun use ->
      delayed := [];
      (* Adding the type again, with checks, after resetting the usage
         tables. *)
      Env.reset_cache ~preserve_persistent_env:true;
      let path, decl = Env.find_type_by_name (lid "r") env in
      let env = Env.add_type ~check:true (ident_of path) decl env in
      ignore
        (Env.lookup_label ~use ~record_form:Legacy ~loc:Location.none Projection
           (lid "f") env);
      Location.formatter_for_warnings := Format.str_formatter;
      List.iter (fun f -> f ()) (List.rev !delayed);
      Printf.printf "after a lookup of f with use %b: %S\n" use
        (Format.flush_str_formatter ()))
    [true; false]

let () =
  let g s = Global_module.create_exn s [] ~hidden_args:[] in
  match
    Env.find_import
      ~chain:[g "Loader"; g "First"]
      (Compilation_unit.Name.of_string "Env_queries_missing")
  with
  | _ -> print_endline "found"
  | exception exn ->
    Location.report_exception Format.str_formatter exn;
    print_string (Format.flush_str_formatter ())

(* Forgetting the persistent structures that aren't loaded removes them from the
   summary too, even below a copy of the types. *)
let () =
  let rec persistent : Env.summary -> string list = function
    | Env_empty -> []
    | Env_persistent (s, id) -> Ident.name id :: persistent s
    | Env_value (s, _, _, _)
    | Env_type (s, _, _)
    | Env_extension (s, _, _)
    | Env_module (s, _, _, _, _, _, _)
    | Env_modtype (s, _, _)
    | Env_class (s, _, _)
    | Env_cltype (s, _, _)
    | Env_open (s, _)
    | Env_functor_arg (s, _)
    | Env_constraints (s, _)
    | Env_copy_types s
    | Env_value_unbound (s, _, _)
    | Env_module_unbound (s, _, _)
    | Env_jkind (s, _, _) ->
      persistent s
  in
  let env = typecheck "module Foo = struct end module Bar = struct end" in
  let env = Env.add_persistent_structure (Ident.create_persistent "Foo") env in
  let env = Env.make_copy_of_types env env in
  let env = Env.add_persistent_structure (Ident.create_persistent "Bar") env in
  Printf.printf "persistent in the summary: %s; after forgetting them: %s\n"
    (String.concat " " (persistent (Env.summary env)))
    (String.concat " "
       (persistent
          (Env.summary (Env.filter_non_loaded_persistent (fun _ -> false) env))));
  let foo = Ident.create_persistent "Foo" in
  let env = typecheck "module Foo = struct end module Bar = struct end" in
  let env = Env.add_persistent_structure (Ident.create_persistent "Bar") env in
  let env = Env.add_persistent_structure (Ident.create_persistent "Baz") env in
  let env = Env.add_persistent_structure foo env in
  Printf.printf "keeping Foo: %s\n"
    (String.concat " "
       (persistent
          (Env.summary (Env.filter_non_loaded_persistent (Ident.same foo) env))))

(* A unit registered as opaque is imported opaquely. *)
let () =
  let name = Compilation_unit.Name.of_string "Env_queries_opaque" in
  let before = Env.is_imported_opaque name in
  Env.register_import_as_opaque name;
  Printf.printf "opaque: before %b, after %b\n" before
    (Env.is_imported_opaque name)
