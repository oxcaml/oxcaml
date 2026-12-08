(* TEST
 flags = "-extension-universe upstream_compatible";
 no-flat-float-array;
 expect;
*)

(* This is the counterpart of [non_float_array.ml] with the float array
   optimization disabled. Float arrays are then ordinary arrays of boxed floats,
   so there is no runtime tag check to skip, and non-float arrays should behave
   like any other array. *)

type t_nonfloat : value non_float
let float_array = [| 1.0000000000000002 |]
let get_first : ('a : value non_float) array -> 'a = fun arr -> arr.(0)
[%%expect{|
type t_nonfloat : value non_float
val float_array : float array = [|1.00000000000000022|]
val get_first : ('a : value non_float). 'a array -> 'a = <fun>
|}]

(* The element is a boxed float, so we get it back unchanged. *)

let x : float =
  let arr : t_nonfloat array = Obj.magic float_array in
  Obj.magic (get_first arr)

[%%expect{|
val x : float = 1.00000000000000022
|}]

let set_first : ('a : value non_float) array -> 'a -> unit = fun arr a -> arr.(0) <- a
[%%expect{|
val set_first : ('a : value non_float). 'a array -> 'a -> unit = <fun>
|}]

let y : int =
  let arr : t_nonfloat array = Obj.magic float_array in
  set_first arr (Obj.magic 42);
  Obj.magic (get_first arr)
[%%expect{|
val y : int = 42
|}]

(* Ordinary array creation never produces an unboxed float array. *)

let make_singleton : ('a : value non_float) -> 'a array = fun x -> [| x |]
[%%expect{|
val make_singleton : ('a : value non_float). 'a -> 'a array = <fun>
|}]

let tag : int =
  let x : t_nonfloat = Obj.magic 1.0 in
  Obj.tag (Obj.repr (make_singleton x))
[%%expect{|
val tag : int = 0
|}]

(* Unlike [float array], [floatarray] is always flat, even when the
   optimization is disabled. *)

let z =
  let a : floatarray = Float.Array.make 1 1.0 in
  assert (Obj.tag (Obj.repr a) = Obj.double_array_tag);
  Float.Array.set a 0 2.0;
  Float.Array.get a 0
[%%expect{|
val z : float = 2.
|}]
