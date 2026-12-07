(* TEST
 flags = "-dlambda -dno-unique-ids -extension-universe upstream_compatible";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* For tests of [genarray] (polymorphic ['a array]), see
   non_float_array-no-flat-float-array.ml: under the float array optimization a
   polymorphic value array specializes to [genarray] (with dynamic
   float-tag checks), whereas with the optimization disabled it
   specializes to [addrarray] like a [non_float] array. *)

(* [non_float] arrays are [addrarray]s. Operations on [addrarray]s
   skip checks related to floats.

   Here we can see that our operations are postfixed with [addr]. *)

let mk (type t : value mod non_float) (x : t) = [| x |]
[%%expect.lambda {|
mk = (function {nlocal = 0} x : addrarray (makearray[addr] x))
|}]
[%%expect.type {|
val mk : ('t : value non_float). 't -> 't array
|}]

let get (type t : value mod non_float) (xs : t array) i = xs.(i)
[%%expect.lambda {|
get =
  (function {nlocal = 0} xs[value<addrarray>] i[value<int>]
    (array.get[addr indexed by int] xs i))
|}]
[%%expect.type {|
val get : ('t : value non_float). 't array -> int -> 't
|}]

let set (type t : value mod non_float) (xs : t array) x i = xs.(i) <- x

[%%expect.lambda {|
set =
  (function {nlocal = 0} xs[value<addrarray>] x i[value<int>] : int
    (array.set[addr indexed by int] xs i x))
|}]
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

[%%expect.lambda {|
*match* =
  (let (xs =[value<addrarray>] (caml_array_make 4 (field_imm 0 X)))
    (seq (array.set[addr indexed by int] xs 1 (field_imm 1 X))
      (array.set[addr indexed by int] xs 2 (field_imm 1 X))
      (if
        (caml_equal (array.get[addr indexed by int] xs 0)
          (array.get[addr indexed by int] xs 3))
        0 (raise (makeblock 0 (getpredef Assert_failure!!) [0: "" 5 2])))
      (if
        (caml_equal (array.get[addr indexed by int] xs 1)
          (array.get[addr indexed by int] xs 2))
        0 (raise (makeblock 0 (getpredef Assert_failure!!) [0: "" 6 2])))
      (if
        (not
          (caml_equal (array.get[addr indexed by int] xs 0)
            (array.get[addr indexed by int] xs 1)))
        0 (raise (makeblock 0 (getpredef Assert_failure!!) [0: "" 7 2])))))
|}]
[%%expect.type {|
|}]
