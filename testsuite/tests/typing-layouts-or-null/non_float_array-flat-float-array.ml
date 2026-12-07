(* TEST
 flags = "-dlambda -dno-unique-ids -extension-universe upstream_compatible";
 flat-float-array;
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Normal arrays are [genarray]s. Due to the float array optimization,
   they must check whether their elements are float or non-float on
   creation, [get] and [set].

   We can see what kind of array we are getting by looking at Lambda. *)

let mk_gen (x : 'a) = [| x |]
[%%expect.lambda {|
mk_gen = (function {nlocal = 0} x? : genarray (makearray[gen] x))
|}]
[%%expect.type {|
val mk_gen : ('a : value_maybe_null). 'a -> 'a array
|}]

let get_gen (xs : 'a array) i = xs.(i)
[%%expect.lambda {|
get_gen =
  (function {nlocal = 0} xs[value<genarray>] i[value<int>]
    (array.get[gen indexed by int] xs i))
|}]
[%%expect.type {|
val get_gen : ('a : value_maybe_null). 'a array -> int -> 'a
|}]

let set_gen (xs : 'a array) x i = xs.(i) <- x
[%%expect.lambda {|
set_gen =
  (function {nlocal = 0} xs[value<genarray>] x? i[value<int>] : int
    (array.set[gen indexed by int] xs i x))
|}]
[%%expect.type {|
val set_gen : ('a : value_maybe_null). 'a array -> 'a -> int -> unit
|}]
