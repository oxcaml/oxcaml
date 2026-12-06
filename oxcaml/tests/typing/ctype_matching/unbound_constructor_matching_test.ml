(* Ported from Leo White (AI)'s tests that kill the mutants of typing/. *)

(* [Ctype.is_moregeneral] on a type constructor that isn't in the environment
   (as when its .cmi is missing): its variance is unknown, so its arguments are
   matched as if it were invariant. Nor is its arity: applications to different
   numbers of arguments don't match. *)

open Test_util

let env = Lazy.force Env.initial

let t = Path.Pident (Ident.create_local "t")

let check name pat subj =
  Printf.printf "%s: %b\n" name (Ctype.is_moregeneral env true pat subj)

let () =
  let pat = scheme (fun () -> Ctype.newconstr t [var ()]) in
  check "'a t is more general than int t" pat
    (Ctype.newconstr t [Predef.type_int]);
  check "int t is more general than bool t"
    (Ctype.newconstr t [Predef.type_int])
    (Ctype.newconstr t [Predef.type_bool]);
  check "int t is more general than 'a t"
    (Ctype.newconstr t [Predef.type_int])
    (scheme (fun () -> Ctype.newconstr t [var ()]));
  check "'a t is more general than (int, bool) t" pat
    (Ctype.newconstr t [Predef.type_int; Predef.type_bool])
