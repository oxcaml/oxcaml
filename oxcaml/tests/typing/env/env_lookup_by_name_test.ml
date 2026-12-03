(* Looking things up in the environment by name: modules can be looked up by
   applications of functors, but the other things can't, and the components of a
   type can be looked up from its path. *)

open Env_test_util

let env =
  typecheck
    {|
module M = struct
  type t = A
  type r = { f : int }
  type u = #{ g : int }
  module type S = sig end
  class c = object end
  class type ct = object end
end
module F (X : sig end) = struct type t end
|}

let loc = Location.none

let app =
  Longident.Lapply (Location.mknoloc (lid "F"), Location.mknoloc (lid "M"))

let case what f show = Printf.printf "%s: %s\n" what (outcome f show)

let path p = Path.name p

let () =
  case "module F(M)"
    (fun () -> Env.lookup_module ~loc app env)
    (fun (p, _, _) -> path p);
  case "value F(M)" (fun () -> Env.lookup_value ~loc app env) found;
  case "type F(M)" (fun () -> Env.lookup_type ~loc app env) found;
  case "module type F(M)" (fun () -> Env.lookup_modtype ~loc app env) found;
  case "class F(M)" (fun () -> Env.lookup_class ~loc app env) found;
  case "class type F(M)" (fun () -> Env.lookup_cltype ~loc app env) found;
  case "kind F(M)" (fun () -> Env.lookup_jkind ~loc app env) found;
  case "constructor F(M)"
    (fun () -> Env.lookup_all_constructors ~loc Positive app env)
    found;
  case "label F(M)"
    (fun () ->
      Env.lookup_all_labels ~record_form:Legacy ~loc Projection app env)
    found;
  case "module type M.S"
    (fun () -> Env.lookup_modtype ~loc (lid "M.S") env)
    (fun (p, _) -> path p);
  case "class type M.ct"
    (fun () -> Env.lookup_cltype ~loc (lid "M.ct") env)
    (fun (p, _) -> path p);
  case "label M.f"
    (fun () ->
      Env.lookup_label ~record_form:Legacy ~loc Projection (lid "M.f") env)
    (fun (l : _ Data_types.gen_label_description) -> l.lbl_name)

(* The labels and constructors of a type, found from its path, are those of the
   right form of record or of a variant. *)
let () =
  let m = module_path env "M" in
  let labels what form p =
    Printf.printf "%s labels of %s: %d\n" what p
      (List.length
         (Env.lookup_all_labels_from_type ~record_form:form ~loc Projection
            (Pdot (m, p))
            env))
  in
  labels "legacy" Legacy "r";
  labels "unboxed" Unboxed_product "r";
  labels "legacy" Legacy "u";
  labels "unboxed" Unboxed_product "u";
  labels "legacy" Legacy "t";
  labels "legacy" Legacy "missing";
  Printf.printf "constructors of missing: %d\n"
    (List.length
       (Env.lookup_all_constructors_from_type ~loc Positive
          (Pdot (m, "missing"))
          env))
