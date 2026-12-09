(* TEST
 compile_only = "true";
 flambda2;
 ocamlopt_flags = "-dcmm -dcanonical-ids -dno-locations";
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte;
 check-ocamlopt.byte-output;
*)

[@@@ocaml.flambda_oclassic]

(* The accesses of [gc_ignorable_array_access.ml], compiled in classic mode.

   The GC can ignore the elements of these arrays. Each load is a load of an
   [int], and no store calls [caml_modify]. *)

external unsafe_get : ('a : value_or_null mod separable). 'a array -> int -> 'a
  = "%array_unsafe_get"

external unsafe_set :
  ('a : value_or_null mod separable). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set"

type ext : value mod external_

let get_int (a : int array) i = unsafe_get a i

let get_int_or_null (a : int or_null array) i = unsafe_get a i

let get_ext (a : ext array) i = unsafe_get a i

let set_int (a : int array) i x = unsafe_set a i x

let set_int_or_null (a : int or_null array) i x = unsafe_set a i x

let set_ext (a : ext array) i x = unsafe_set a i x

(* The GC must scan the elements of this array. *)

let get_string (a : string array) i = unsafe_get a i

let set_string (a : string array) i x = unsafe_set a i x

(* Arrays of unboxed products. In the first, the GC can ignore the [int]
   component and must scan the [string] component. The GC never scans the
   second, which has a [float#] component. *)

external[@layout_poly] get_product :
  ('a : any mod separable). 'a array -> int -> 'a = "%array_unsafe_get"

external[@layout_poly] set_product :
  ('a : any mod separable). 'a array -> int -> 'a -> unit = "%array_unsafe_set"

let get_int_string (a : #(int * string) array) i = get_product a i

let set_int_string (a : #(int * string) array) i x = set_product a i x

let get_int_float (a : #(int * float#) array) i = get_product a i

let set_int_float (a : #(int * float#) array) i x = set_product a i x
