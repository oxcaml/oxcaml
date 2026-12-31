(* Third unit in [inlining_units.ml]'s chain: calls only [Inlining_units_b]
   (using [Inlining_units_a.S] as a signature), transitively inlining code
   from [Inlining_units_a]. *)

module A = Inlining_units_a

module B = Inlining_units_b

let () = print_endline "init c"

let add2 = B.make_adder2 5

let[@inline always] make_adder3 n =
  let g = B.make_adder2 n in
  let[@inline never] h x = g (g x) in
  h

let[@inline always] show x = B.show_twice "c" x

let[@inline always] parity n = B.parity n

let[@inline always] counter_sum init = B.counter_sum init + B.counter_sum 1

let[@inline always] helper x = B.helper_twice x

module SS = B.Sum2 (struct
  type t = string

  let zero = ""

  let add = ( ^ )

  let to_string s = s
end)

module [@inline always] Sum3 (X : A.S) = struct
  include B.Sum2 (X)

  let show3 l = show2 l ^ "!"
end

let[@inline always] raise_c n =
  match B.raise_b n with
  | exception B.B_error s -> "caught " ^ s
  | n -> string_of_int n

let[@inline always] sum_scaled l = B.sum_scaled 3 l

let[@inline always] partial a b c = B.partial a b c

let[@inline always] over a = B.over a 10 100

let[@inline always] float_sum x = B.float_sum x 0.5

let[@inline always] int64_sum x = B.int64_sum x 5L
