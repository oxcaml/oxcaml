(* First unit in [inlining_units.ml]'s chain: defines closures and functors
   inlined by downstream units. *)

let () = print_endline "init a"

let[@inline never] opaque x = Sys.opaque_identity x

let state = ref 0

(* Inlining [make_adder] allocates [add] in other units from this unit's
   code. *)
let[@inline always] make_adder n =
  let[@inline never] add x =
    incr state;
    x + n
  in
  add

(* Closure capturing value slots of mixed kinds ([string], [float], [int]). *)
let[@inline always] make_show (name : string) (scale : float) (offset : int) =
  let[@inline never] show x =
    Printf.sprintf "%s:%.1f" name (float_of_int (x + offset) *. scale)
  in
  show

(* Mutually recursive functions inlined in downstream units. *)
let rec even n = if n = 0 then true else odd (n - 1)

and odd n = if n = 0 then false else even (n - 1)

(* Multi-function set sharing value slots, allocated at each inline site. *)
let[@inline always] make_counter init step =
  let r = ref init in
  let rec get () = !r
  and bump () =
    r := !r + step;
    get ()
  and reset () =
    r := init;
    bump ()
  in
  get, bump, reset

(* Closed function called directly without a closure from inlined
   [use_helper]. *)
let[@inline never] helper x y = (x * 10) + y

let[@inline always] use_helper x = helper x 1 + helper 2 x

let[@inline never] not_inlined f x = f (f x)

module type S = sig
  type t

  val zero : t

  val add : t -> t -> t

  val to_string : t -> string
end

module [@inline always] Sum (X : S) = struct
  let sum l = List.fold_left X.add X.zero l

  let rec sum_rec = function [] -> X.zero | x :: l -> X.add x (sum_rec l)

  let show l = X.to_string (sum l) ^ "/" ^ X.to_string (sum_rec l)

  let counter = ref 0

  let[@inline never] next () =
    incr counter;
    !counter
end

module Int_s = struct
  type t = int

  let zero = 0

  let add = ( + )

  let to_string = string_of_int
end

exception A_error of int

let[@inline always] raise_a n = if n > 0 then raise (A_error n) else n

let[@specialise always] rec fold f acc = function
  | [] -> acc
  | x :: l -> fold f (f acc x) l

(* Inlined factories producing closures for cross-unit partial and
   over-calls. *)
let[@inline always] curried a =
  let[@inline never] f b c d = a + (b * 10) + (c * 100) + (d * 1000) in
  f

let[@inline always] returns_function a =
  let[@inline never] f b =
    let[@inline never] g c = a + b + c in
    g
  in
  f

(* Closures capturing [float] and [int64] values across units. *)
let[@inline always] make_float_adder (x : float) =
  let[@inline never] add (y : float) = x +. y in
  add

let[@inline always] make_int64_adder (x : int64) =
  let[@inline never] add (y : int64) = Int64.add x y in
  add
