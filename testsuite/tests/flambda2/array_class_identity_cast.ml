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

(* The specialization of an access trusts the class that the type of the array
   gives its elements. [cast] changes the element type of an array and leaves
   no primitive, so [store] and [load] access an array whose type still says
   that its elements are tagged integers: the store does not call
   [caml_modify] and the load is of an [int], although the type at the access
   is [string array]. A program that stores a string in this way is wrong.

   This output is deliberate. The compiler trusts the declared type of a
   scalar in the same way: a string that reaches a function [f (x : int)]
   through such a cast is held in a register that the GC does not scan. *)

external cast : int array -> string array = "%identity"

let store (a : int array) (s : string) = (cast a).(0) <- s

let load (a : int array) = (cast a).(0)

(* [Obj.magic] is the primitive [%obj_magic], whose result has no type that
   Simplify knows, so these accesses are not specialized: the store calls
   [caml_modify] and the load is of a [val]. *)

let store_magic (a : int array) (s : string) =
  (Obj.magic a : string array).(0) <- s

let load_magic (a : int array) = (Obj.magic a : string array).(0)
