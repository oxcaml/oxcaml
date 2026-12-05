(* The names bound in an environment: which names are bound, how many times
   an identifier is shadowed (its index), what the folds over a module's
   components and over the shadowed definitions of a type find. *)

open Env_test_util

let env1 =
  typecheck
    {|
let x = 1
type t
module X = struct end
module type T = sig end
class c = object end
class type ct = object end
module M = struct
  let x = 2
  type t
  module type T = sig end
  class c = object end
  class type ct = object end
  module N = struct end
  type r = { f : int }
end
module F (_ : sig end) = struct end
|}

let first name f = ident_of (f env1 name)

let x1 = first "x" value_path

let t1 = first "t" (fun env n -> fst (Env.find_type_by_name (lid n) env))

let mx1 = first "X" module_path

let mt1 =
  first "T" (fun env n -> fst (Env.find_modtype_by_name_lazy (lid n) env))

let c1 = first "c" (fun env n -> fst (Env.find_class_by_name (lid n) env))

let ct1 = first "ct" (fun env n -> fst (Env.find_cltype_by_name (lid n) env))

(* Shadow each of them, once directly and once by opening [M]. *)
let env2 =
  typecheck ~env:env1
    {|
let x = 3
type t
module X = struct end
module type T = sig end
class c = object end
class type ct = object end
open M
|}

let index what f id =
  Printf.printf "index of the first %s: %s\n" what
    (match f id env2 with Some i -> string_of_int i | None -> "none")

let () =
  index "x" Env.find_value_index x1;
  index "t" Env.find_type_index t1;
  index "X" Env.find_module_index mx1;
  index "T" Env.find_modtype_index mt1;
  (* Typing a class declaration enters its class and class type more than
     once, so only check that they are shadowed. *)
  let shadowed what f id =
    Printf.printf "the first %s is shadowed: %b\n" what
      (match f id env2 with Some i -> i > 0 | None -> false)
  in
  shadowed "c" Env.find_class_index c1;
  shadowed "ct" Env.find_cltype_index ct1;
  (* Copying the types and adding a lock keep the index. *)
  Printf.printf "index of the first x in a copy under a lock: %s\n"
    (match
       Env.find_value_index x1
         (Env.add_region_lock (Env.make_copy_of_types env2 env2))
     with
    | Some i -> string_of_int i
    | None -> "none");
  index "y, which is not bound" Env.find_value_index (Ident.create_local "y")

let () =
  Printf.printf "bound: type t %b, module type T %b, class c %b, \
                 class type ct %b, type u %b\n"
    (Env.bound_type "t" env1) (Env.bound_modtype "T" env1)
    (Env.bound_class "c" env1) (Env.bound_cltype "ct" env1)
    (Env.bound_type "u" env1)

(* The names that [fold] finds, except those of predefined types. *)
let names fold lid =
  fold
    (fun name _ _ acc ->
      if Env.bound_type name (Lazy.force Env.initial) then acc else name :: acc)
    lid env1 []
  |> List.sort String.compare |> String.concat " "

let () =
  let m = Some (lid "M") and f = Some (lid "F") in
  Printf.printf "types: %s\n" (names Env.fold_types None);
  Printf.printf "types in M: %s\n" (names Env.fold_types m);
  Printf.printf "module types in M: %s\n" (names Env.fold_modtypes m);
  Printf.printf "classes in M: %s\n" (names Env.fold_classes m);
  Printf.printf "class types in M: %s\n" (names Env.fold_cltypes m);
  Printf.printf "modules in M: %s\n" (names Env.fold_modules m);
  (* A functor has no components. *)
  Printf.printf "types in F: [%s]\n" (names Env.fold_types f);
  Printf.printf "modules in F: [%s]\n" (names Env.fold_modules f);
  Printf.printf "labels in F: %d\n"
    (Env.fold_labels Legacy (fun _ n -> n + 1) f env1 0);
  (* [M.N] is a module, but M has no constructor named [N]. *)
  Printf.printf "constructors in M: %d\n"
    (Env.fold_constructors (fun _ n -> n + 1) m env1 0)

(* The types that [t] shadows, wherever it is defined. *)
let () =
  let shadowed p =
    List.length (Env.find_shadowed_types p env2) |> string_of_int
  in
  let f = module_path env2 "F" and m = module_path env2 "M" in
  Printf.printf "types shadowed by M.t: %s, M.N.t: %s, F(M).t: %s, F.t: %s\n"
    (shadowed (Pdot (m, "t")))
    (shadowed (Pdot (Pdot (m, "N"), "t")))
    (shadowed (Pdot (Papply (f, m), "t")))
    (shadowed (Pdot (f, "t")))
