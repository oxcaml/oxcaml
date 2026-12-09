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

(* [get] and [set] access an array of any values: the load is of a [val] and
   the store calls [caml_modify]. Where they are inlined at an array whose
   elements the GC can ignore, the access is specialized to the class of those
   elements: the load is of an [int], so that no register holding the element
   is a root, and the store does not call [caml_modify]. *)

external unsafe_get :
  ('a : value_or_null mod non_float). 'a array -> int -> 'a
  = "%array_unsafe_get"

external unsafe_set :
  ('a : value_or_null mod non_float). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set"

let[@inline] get a i = unsafe_get a i

let[@inline] set a i x = unsafe_set a i x

type ext : value mod external_ non_float

(* The kind of a parameter that is an array of values has the class of the
   elements. The GC can ignore the elements of these arrays. *)

let get_int (a : int array) i = get a i

let set_int (a : int array) i x = set a i x

let get_int_or_null (a : int or_null array) i = get a i

let set_int_or_null (a : int or_null array) i x = set a i x

let get_ext (a : ext array) i = get a i

let set_ext (a : ext array) i x = set a i x

(* The type of an array that is made here has the class of its elements. *)

let int_array (x : int) i =
  let a = [| x; x |] in
  set a i x;
  get a i

let int_or_null_array (x : int or_null) i =
  let a = [| x; x |] in
  set a i x;
  get a i

let ext_array (x : ext) i =
  let a = [| x; x |] in
  set a i x;
  get a i

(* A mutable array of more than four constants is a copy of an immutable
   array. The copy has the class of its own array kind. *)

let int_or_null_literal i (x : int or_null) =
  let a = [| Null; Null; Null; Null; Null; Null |] in
  set a i x;
  get a i

(* The GC must scan the elements of these arrays. *)

let get_string (a : string array) i = get a i

let set_string (a : string array) i x = set a i x

let string_array (x : string) i =
  let a = [| x; x |] in
  set a i x;
  get a i

(* The immutable array that this array is a copy of holds no block. *)

let string_or_null_literal i (x : string or_null) =
  let a = [| Null; Null; Null; Null; Null; Null |] in
  set a i x;
  get a i
