(* TEST
 compile_only = "true";
 flambda2;
 flat-float-array;
 ocamlopt_flags = "-dcmm -dcanonical-ids -dno-locations";
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
 check-ocamlopt.byte-output;
*)

[@@@ocaml.flambda_o3]

(* With the float array optimization, [get] and [set] test whether the array
   is a flat float array. Where they are inlined at an array of values, the
   test goes away and the access is specialized as in
   [array_class_specialization.ml]. *)

let[@inline] get a i = Array.unsafe_get a i

let[@inline] set a i x = Array.unsafe_set a i x

type ext : value mod external_ non_float

(* The GC can ignore the elements of these arrays. *)

let get_int (a : int array) i = get a i

let set_int (a : int array) i x = set a i x

let int_or_null_array (x : int or_null) i =
  let a = [| x; x |] in
  set a i x;
  get a i

let ext_array (x : ext) i =
  let a = [| x; x |] in
  set a i x;
  get a i

(* The GC must scan the elements of these arrays. *)

let get_string (a : string array) i = get a i

let set_string (a : string array) i x = set a i x

let string_array (x : string) i =
  let a = [| x; x |] in
  set a i x;
  get a i
