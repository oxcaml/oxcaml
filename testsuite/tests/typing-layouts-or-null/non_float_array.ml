(* TEST
 flags = "-dlambda -dno-unique-ids -extension-universe upstream_compatible";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* For tests of [genarray] (polymorphic ['a array]), see
   non_float_array-no-flat-float-array.ml: under the float array optimization a
   polymorphic value array specializes to [genarray] (with dynamic
   float-tag checks), whereas with the optimization disabled it
   specializes to [addrarray] like a [non_float] array. *)

(* [non_float] arrays are [addrarray]s. Operations on [addrarray]s
   skip checks related to floats.

   Here we can see that our operations are postfixed with [addr]. *)

let mk (type t : value mod non_float) (x : t) = [| x |]
[%%expect.type {|

val mk : ('t : value non_float). 't -> 't array
|}]

let get (type t : value mod non_float) (xs : t array) i = xs.(i)
[%%expect.type {|
val get : ('t : value non_float). 't array -> int -> 't
|}]

let set (type t : value mod non_float) (xs : t array) x i = xs.(i) <- x
[%%expect.type {|
val set : ('t : value non_float). 't array -> 't -> int -> unit
|}]

(* A concrete example. *)

module X : sig
  type t : immutable_data

  val x1 : t
  val x2 : t
end = struct
  type t = { a: string; b: int }

  let x1 = { a = "first"; b = 1 }
  let x2 = { a = "second"; b = 2 }
end
[%%expect.type {|
module X : sig type t : immutable_data val x1 : t val x2 : t end
|}]

(* Create an [addrarray] and perform [addr] operations on it. *)

let () =
  let xs = Array.make 4 X.x1 in
  xs.(1) <- X.x2;
  xs.(2) <- X.x2;
  assert (xs.(0) = xs.(3));
  assert (xs.(1) = xs.(2));
  assert (not (xs.(0) = xs.(1)))
;;
[%%expect.type {|

|}]
