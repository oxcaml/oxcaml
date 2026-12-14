(* Expects the contents to be 0. The first exchange does not happen, and the
   others do. Each returns the contents before it: 0, then 0 to [n - 1]. If an
   exchange that happens returned the result of the exchange before it, each
   would return 0. *)
let[@inline never] [@local never] sum_of_previous_contents (r : int Atomic.t) n
    =
  let sum = ref 0 in
  for i = -1 to n - 1 do
    sum := !sum + Atomic.compare_exchange r i (i + 1)
  done;
  !sum

let[@inline never] [@local never] compare_exchange (r : int Atomic.t) expected
    desired =
  Atomic.compare_exchange r expected desired

(* The contents may be a pointer. Both arguments are [None], which is not a
   pointer, so that the compiler uses the atomic instruction and not a call to
   the runtime. The exchange does not happen unless the contents are [None]:
   this checks a result that is a pointer. *)
let[@inline never] [@local never] contents (r : int option Atomic.t) =
  Atomic.compare_exchange r None None

let[@inline never] [@local never] compare_and_set (r : int Atomic.t) expected
    desired =
  Atomic.compare_and_set r expected desired
