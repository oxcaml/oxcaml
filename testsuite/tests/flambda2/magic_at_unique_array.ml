(* TEST
 compile_only = "true";
 flambda2;
 ocamlopt_flags = "-dcmm -dcanonical-ids -dno-locations";
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
 check-ocamlopt.byte-output;
*)

[@@@ocaml.flambda_o3]

(* [Obj.magic_at_unique] changes the type of its argument, as [Obj.magic]
   does. Like [Obj.magic] it is the primitive [%obj_magic], whose result has no
   type that Simplify knows. So Simplify does not use the type of [a], an
   array of tagged integers, for these accesses to it as an array of strings:
   the store has a write barrier and the load is of a [val]. *)

let store (a : int array @ unique) (s : string) =
  (Obj.magic_at_unique a : string array).(0) <- s

let load (a : int array @ unique) = (Obj.magic_at_unique a : string array).(0)
