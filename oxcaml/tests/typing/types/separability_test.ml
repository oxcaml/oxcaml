(* The separability of a cyclic type abbreviation that the compiler can't build:
   with [-rectypes], [type 'x u = (('x, 'n) ub as 'n)] makes [Typedecl] overflow
   the stack before separability is checked. *)

open Types
open Types_test_util

let mode : Separability.t -> string = function
  | Ind -> "Ind"
  | Sep -> "Sep"
  | Deepsep -> "Deepsep"

let () =
  section "cyclic abbreviation";
  let _, env =
    typecheck "type ('a, 'b) ub = B of 'b [@@unboxed] type 'x u = 'x"
  in
  let ub, _ = Env.find_type_by_name (Longident.Lident "ub") env in
  let decl = find_type env "u" in
  let x = List.hd decl.type_params in
  let abbreviation manifest =
    Typedecl_separability.compute_decl env
      { decl with type_manifest = Some manifest }
    |> List.map mode |> String.concat ", "
  in
  (* [ub] is unboxed, so it is separable if its second argument is. *)
  Printf.printf "('x, int) ub: %s\n"
    (abbreviation
       (Btype.newgenty (Tconstr (ub, [x; Predef.type_int], ref Mnil))));
  (* For [('x, 'n) ub as 'n], that is the cyclic hypothesis being checked, which
     can't be used: the check falls back to requiring the free variables to be
     deeply separable. *)
  let n = Btype.newgenvar (Jkind.Builtin.value ~why:Boxed) in
  let cyclic = Btype.newgenty (Tconstr (ub, [x; n], ref Mnil)) in
  link_type n cyclic;
  Printf.printf "('x, 'n) ub as 'n: %s\n" (abbreviation cyclic)
