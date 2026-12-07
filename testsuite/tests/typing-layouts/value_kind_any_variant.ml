(* TEST
 flags = "-extension layouts_alpha -dlambda -dno-unique-ids";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* This lambda test should show that value_kind for [opt] contains its
   constructors (be [Pvariant _] rather than [Pgenval]) *)

type ('a : any) t = A of 'a | B
[%%expect.type {|
type ('a : any) t = A of 'a | B
|}]

let f (b : bool) (x : int) =
  let opt = if b then B else A x in
  match opt with B -> 1 | A x -> x
[%%expect.lambda {|
f =
  (function {nlocal = 0} b[value<int>] x[value<int>] : int
    (region
      (let
        (opt =[value<(consts (0)) (non_consts ([0: value<int>]))>]
           (if b 0 (makelocalblock 0 (value<int>) x)))
        (if (isint opt) 1 (field_imm 0 opt)))))
|}]
[%%expect.type {|
val f : bool -> int -> int
|}]

external box_float : float# -> float = "%box_float"
[%%expect.type {|
external box_float : float# -> float = "%box_float"
|}]

let g (b : bool) (x : float#) =
  let opt = if b then B else A x in
  match opt with B -> 0.0 | A x -> box_float x
[%%expect.lambda {|
g =
  (function {nlocal = 0} b[value<int>] x[float] : float
    (region
      (let
        (opt =[value<(consts (0)) (non_consts ([0: float64]))>]
           (if b 0 (makelocalblock 0 (float64) x)))
        (if (isint opt) 0.0 (%float_of_float# (mixedfield 0  (float64) opt))))))
|}]
[%%expect.type {|
val g : bool -> float# -> float
|}]

(* The field's sort is undetermined, so the value_kind stays conservative *)
let opaque (type a : any) (r : a t) = r
[%%expect.lambda {|
opaque =
  (function {nlocal = 0} r[value<(consts (0)) (non_consts ([0: ?]))>]
    : (consts (0)) (non_consts ([0: ?])) r)
|}]
[%%expect.type {|
val opaque : ('a : any). 'a t -> 'a t
|}]

(* It is important that this is NOT Pintval or Pvariant with all-"constant"
   args, as any-refined-to-void is represented as a block rather than an
   immediate. *)
let containing_void (r : unit# t) = r
[%%expect.lambda {|
containing_void =
  (function {nlocal = 0} r[value<(consts (0)) (non_consts ([0: void]))>]
    : (consts (0)) (non_consts ([0: void])) r)
|}]
[%%expect.type {|
val containing_void : unit# t -> unit# t
|}]
