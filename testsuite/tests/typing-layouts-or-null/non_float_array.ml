(* TEST
 flags = "-extension-universe upstream_compatible";
 flat-float-array;
 expect;
*)

(* Due to the float array optimization, float arrays are represented unboxed,
   and code that accesses arrays generically needs to check their tag
   at runtime.

   [('a : value non_float) array]s should never contain floats, so we should be
   able to skip this check. We test this by building a float array and using
   [Obj.magic] to pass it to a function that expects a non-float array. If it
   reinterprets the float as a tagged integer, we can be confident that it
   bypassed the runtime tag check. *)

type t_nonfloat : value non_float
let float_array = [| 1.0000000000000002 |]
let get_first : ('a : value non_float) array -> 'a = fun arr -> arr.(0)
[%%expect{|
type t_nonfloat : value non_float
val float_array : float array = [|1.00000000000000022|]
val get_first : ('a : value non_float). 'a array -> 'a = <fun>
|}]

let x : int =
  let arr : t_nonfloat array = Obj.magic float_array in
  Obj.magic (get_first arr)

[%%expect{|
val x : int = 2303591209400008704
|}]

(* If we remove non_float, the following crashes after we try to dereference the
   tagged integer 42. *)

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

(* Creating a generic array whose first element is a boxed float produces an
   unboxed float array (tag [Obj.double_array_tag]). Creating a non-float array
   should skip this check and produce an ordinary block with tag 0, even if we
   sneak a float in. *)

(* If we remove non_float, [make_singleton] detects the float at runtime and sets
   Double_array_tag (254). *)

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
