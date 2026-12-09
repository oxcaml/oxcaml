(* TEST
 stack-allocation;
 setup-ocamlc.byte-build-env;
 flags = "-dlambda -dno-unique-ids";
 ocamlc.byte;
 check-ocamlc.byte-output;
*)

(* An access to an array of values is specialized to the class of the elements,
   which says whether an element may be null, a pointer to a block outside the
   heap or a pointer to a block in the heap. *)

external[@layout_poly] get : ('a : any mod separable). 'a array -> int -> 'a
  = "%array_unsafe_get"

external[@layout_poly] set :
  ('a : any mod separable). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set"

type ext : value mod external_ non_float

let get_int (a : int array) = get a 0
let get_int_or_null (a : int or_null array) = get a 0
let get_ext (a : ext array) = get a 0
let get_ext_or_null (a : ext or_null array) = get a 0
let get_string (a : string array) = get a 0
let get_string_or_null (a : string or_null array) = get a 0

let set_int (a : int array) x = set a 0 x
let set_int_or_null (a : int or_null array) x = set a 0 x
let set_ext (a : ext array) x = set a 0 x
let set_ext_or_null (a : ext or_null array) x = set a 0 x
let set_string (a : string array) x = set a 0 x
let set_string_or_null (a : string or_null array) x = set a 0 x

(* Each value in an unboxed product has its own class. The GC scans the first
   two arrays and ignores the others. *)

let get_int_and_string (a : #(int * string) array) = get a 0
let get_string_or_null_and_int (a : #(string or_null * int) array) = get a 0
let get_int_and_int_or_null (a : #(int * int or_null) array) = get a 0
let get_int_and_ext (a : #(int * ext) array) = get a 0
let get_int_and_float (a : #(int * float#) array) = get a 0

let set_int_and_string (a : #(int * string) array) x = set a 0 x
let set_int_and_int_or_null (a : #(int * int or_null) array) x = set a 0 x
let set_int_and_ext (a : #(int * ext) array) x = set a 0 x
