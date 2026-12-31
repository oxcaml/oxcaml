(* Second unit in [inlining_units.ml]'s chain: inlines [Inlining_units_a] into
   functions that downstream units inline in turn. *)

module A = Inlining_units_a

let () = print_endline "init b"

let add1 = A.make_adder 1

(* Inlined into [C], which then allocates closures of [A]'s code. *)
let[@inline always] make_adder2 n =
  let f = A.make_adder n in
  let[@inline never] g x = f (f x) in
  g

let[@inline always] show_twice name x =
  let show = A.make_show name 1.5 2 in
  show x ^ "," ^ show (x + 1)

let[@inline always] parity n = A.even n, A.odd n

let[@inline always] counter_sum init =
  let get, bump, reset = A.make_counter init 3 in
  let a = bump () in
  let b = bump () in
  let c = reset () in
  a + b + c + get ()

let[@inline always] helper_twice x = A.use_helper x + A.use_helper (x + 1)

module [@inline always] Sum2 (X : A.S) = struct
  module M = A.Sum (X)

  let show2 l = M.show l ^ "+" ^ M.show (List.rev l)

  let next = M.next
end

module SI = A.Sum (A.Int_s)

exception B_error of string

let[@inline always] raise_b n =
  match A.raise_a n with
  | exception A.A_error k -> raise (B_error (string_of_int k))
  | n -> n

let[@inline always] sum_scaled k l = A.fold (fun acc x -> acc + (k * x)) 0 l

let[@inline always] partial a = A.curried a 1

let[@inline always] over a b c = A.returns_function a b c

let[@inline always] float_sum x y = A.make_float_adder x y

let[@inline always] int64_sum x y = A.make_int64_adder x y

(* Local closure capturing closures allocated from [A]'s exported code. *)
let apply_adders =
  let adders = List.map (fun n -> A.make_adder n) [1; 2; 3] in
  fun x -> List.map (fun f -> f x) adders
