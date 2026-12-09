(* TEST
 compile_only = "true";
 flambda2;
 setup-ocamlopt.byte-build-env;
 ocamlopt.byte with dump-simplify;
 check-fexpr-dump;
*)

[@@@ocaml.flambda_o3]

(* An access to an array of values has the class of the element type, which
   says whether an element may be null. Each value in an unboxed product has
   its own class. *)

external[@layout_poly] get : ('a : any mod separable). 'a array -> int -> 'a
  = "%array_unsafe_get"

external[@layout_poly] set :
  ('a : any mod separable). 'a array -> int -> 'a -> unit
  = "%array_unsafe_set"

let get_string (a : string array) = get a 0
let get_string_or_null (a : string or_null array) = get a 0
let get_int_or_null (a : int or_null array) = get a 0

let set_string (a : string array) x = set a 0 x
let set_string_or_null (a : string or_null array) x = set a 0 x
let set_int_or_null (a : int or_null array) x = set a 0 x

let get_int_and_string (a : #(int * string) array) = get a 0
let get_int_or_null_and_string (a : #(int or_null * string) array) = get a 0
let set_int_and_string (a : #(int * string) array) x = set a 0 x

(* An array that is made with a null element stays an array, although its
   class says that no element is null: [cast] gives null the type [string]. *)

external cast : string or_null -> string = "%identity"

let null_in_literal () = [| cast Null |]
