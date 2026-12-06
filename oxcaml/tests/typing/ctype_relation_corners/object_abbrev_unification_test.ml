(* Unifying [a = < m : b >] with [b = < m : c >], where [type c = < m : c >] (so
   that [a], [b] and [c] are all equal): unifying the fields unifies [b] with
   [c], which makes [b] (and so [a]) an alias of the abbreviation [c]. The
   unified type is then [c] rather than an object type, whose abbreviation name
   there is no need to update. *)

open Test_util

let env = typecheck "type c = < m : c >"

let () =
  let c = constr env "c" [] in
  let b = obj (field "m" c (Ctype.newty Tnil)) in
  let a = obj (field "m" b (Ctype.newty Tnil)) in
  Printf.printf "unify < m : b > and b = < m : c >: %b\n" (unifies env a b);
  Printf.printf "  a: %s\n  b: %s\n" (to_string a) (to_string b)
