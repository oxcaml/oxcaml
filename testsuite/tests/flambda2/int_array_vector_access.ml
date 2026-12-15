(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-raw;
 check-fexpr-dump;
*)

[@@@ocaml.flambda_o3]

(* A vector load from and a vector store to an [int array]. These primitives do
   not check the type of the array, so its elements can be null: the array kind
   of each access is the class of a tagged integer or null. *)

external get : int array -> int -> int64x2# = "%caml_int_array_get128u#"

external set : int array -> int -> int64x2# -> unit
  = "%caml_int_array_set128u#"

let get a i = get a i

let set a i x = set a i x
