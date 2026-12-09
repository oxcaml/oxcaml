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

(* [%array_of_iarray] views an immutable array as a mutable one without a copy.
   An [iarray] is covariant in the type of its elements, so [b] may be given a
   block, although the array [a] that it is a view of was made to hold only
   tagged integers. The accesses to [b] are not specialized to the class of the
   elements of [a]: the store calls [caml_modify] and the load is of a [val]. *)

external freeze : 'a array -> 'a iarray = "%array_to_iarray"

external thaw : 'a iarray -> 'a array = "%array_of_iarray"

type small =
  [ `A
  | `B ]

type big =
  [ `A
  | `B
  | `C of string ]

let store (a : small array) (x : big) =
  let b : big array = thaw (freeze a :> big iarray) in
  b.(0) <- x

let load (a : small array) : big =
  let b : big array = thaw (freeze a :> big iarray) in
  b.(0)
