(* Dependency of [multi_return_units.ml]: functions returning unboxed
   products, which other units call directly, call through their closures,
   and inline. *)

module Float_u = Stdlib_upstream_compatible.Float_u

let[@inline never] opaque x = Sys.opaque_identity x

let[@inline never] divmod x y = #(x / y, x mod y)

(* Unboxed floats and a boxed value. *)
let[@inline never] stats a b = #(Float_u.add a b, Float_u.mul a b, "stats")

(* A void component and a nested product. *)
let[@inline never] nested x : #(int * #(unit# * float#) * int) =
  #(x, #(#(), Float_u.of_int (x * 2)), x + 1)

(* A closure with a value slot, allocated in this unit. *)
let[@inline never] make_scaler k =
  let[@inline never] scale x = #(x * k, x + k) in
  scale

(* Inlining [make_shift] allocates [shift] in other units from this unit's
   code. *)
let[@inline always] make_shift k =
  let[@inline never] shift x y = #(x + k, y - k) in
  shift

(* Mutually recursive functions returning different numbers of values. *)
let rec collatz n steps =
  if n = 1 then #(steps, n) else collatz (next n) (steps + 1)

and next n = if n mod 2 = 0 then n / 2 else (3 * n) + 1

(* Functions taking a function that returns a product. *)
let[@inline never] apply_pair (f : int -> #(int * int)) x =
  let #(a, b) = f x in
  a + b

let[@inline always] apply_pair_inlined (f : int -> #(int * int)) x =
  let #(a, b) = f x in
  a * b

(* Inlining [sum_and_count] makes other units call [go] directly. *)
let[@inline always] sum_and_count l =
  let rec go l sum count =
    match l with
    | [] -> #(sum, count)
    | x :: l -> go l (sum + x) (count + 1)
  in
  go l 0 0
