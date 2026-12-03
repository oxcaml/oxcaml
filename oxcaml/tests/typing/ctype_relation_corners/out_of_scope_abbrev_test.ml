(* Unifying [a = < m : 'x >] with [a p], where [type 'a p = < m : 'a >] and
   ['x] is a type variable at a level below the scope of [p]: [a] occurs in
   [a p], so unification makes the abbreviation recursive, unless it has been
   expanded. Unifying the methods unifies ['x] with [a], which expands [a p] in
   place, as [p] would escape its scope at the level of ['x]. The unified type
   is the recursive object type [< m : 'x > as 'x]. (In the compiler, the
   types to unify are at levels where the abbreviations they mention are in
   scope.) *)

open Test_util

let env = typecheck "type 'a p = < m : 'a >"

let () =
  let x = Ctype.newvar2 0 (Jkind.Builtin.value ~why:Object_field) in
  let a = obj (field "m" x (Ctype.newty Tnil)) in
  let a_p = constr env "p" [a] in
  Printf.printf "unify < m : 'x > and < m : 'x > p: %b\n" (unifies env a a_p);
  Printf.printf "  'x: %s\n  a p: %s\n" (to_string x) (to_string a_p)
