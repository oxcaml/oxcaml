(* [Typedtree.loc_of_decl], which tools use (through [.cms] files), names
   each kind of declaration by the name that it declares; and the
   [locality_mode_*_map] functions, which only Merlin uses, apply a function
   to the mode itself. *)

let src =
  {|
external e : int -> int = "e"
let v, w = 1, 2
let (u as z) = 3
type t = A of int | B of { l : int }
type ext = ..
type ext += C
module M = struct end
module _ = struct end
module type S = sig
  module N : sig end
  module _ : sig end
  module O := M
end
class c = object end
class type ct = object end
kind_ k = value
|}

let kind : Typedtree.item_declaration -> string = function
  | Value _ -> "value"
  | Value_binding _ -> "value binding"
  | Type _ -> "type"
  | Constructor _ -> "constructor"
  | Extension_constructor _ -> "extension constructor"
  | Label _ -> "label"
  | Module _ -> "module"
  | Module_substitution _ -> "module substitution"
  | Module_binding _ -> "module binding"
  | Module_type _ -> "module type"
  | Class _ -> "class"
  | Class_type _ -> "class type"
  | Jkind _ -> "kind"

let () =
  let lexbuf = Lexing.from_string src in
  Location.init lexbuf "test.ml";
  let str = Parse.implementation lexbuf in
  let tstr, _, _, _, _, _ =
    Typemod.type_structure (Lazy.force Env.initial) str
  in
  let decls = ref [] in
  Cmt_format.iter_declarations (Implementation tstr) ~f:(fun uid decl ->
    decls := (uid, decl) :: !decls);
  (* Sort by position in the source, for a deterministic order. *)
  let decls =
    List.stable_sort
      (fun (uid1, d1) (uid2, d2) ->
        let pos uid d =
          (Typedtree.loc_of_decl ~uid d).loc.loc_start.pos_cnum
        in
        compare (pos uid1 d1, kind d1) (pos uid2 d2, kind d2))
      !decls
  in
  List.iter
    (fun (uid, decl) ->
      Printf.printf "%s: %S\n" (kind decl)
        (Typedtree.loc_of_decl ~uid decl).txt)
    decls;
  (* A value binding asked about a uid it doesn't bind has no name. *)
  List.iter
    (fun (_, decl) ->
      match (decl : Typedtree.item_declaration) with
      | Value_binding _ ->
        Printf.printf "value binding, other uid: %S\n"
          (Typedtree.loc_of_decl ~uid:Shape.Uid.internal_not_actually_unique
             decl).txt
      | _ -> ())
    [List.find (fun (_, d) -> kind d = "value binding") decls]

let () =
  let global = Mode.Locality.Const.Global in
  let r = Typedtree.create_locality_mode_r (Mode.Locality.of_const global) in
  let l = Typedtree.create_locality_mode_l (Mode.Locality.of_const global) in
  Printf.printf "locality_mode_r_map: %b\n"
    (Typedtree.locality_mode_r_map Mode.Locality.zap_to_ceil_exn r = global);
  Printf.printf "locality_mode_l_map: %b\n"
    (Typedtree.locality_mode_l_map Mode.Locality.zap_to_floor_exn l = global)
