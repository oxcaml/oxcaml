(* TEST
 flags = "-extension layouts_alpha -dlambda -dno-unique-ids";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* This lambda test should show that value_kind for [opt] contains its
   constructors (be [Pvariant _] rather than [Pgenval]) *)

type ('a : any) t = A of 'a | B
[%%expect.type {|

type ('a : any) t = A of 'a | B
|}]

let f (b : bool) (x : int) =
  let opt = if b then B else A x in
  match opt with B -> 1 | A x -> x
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
[%%expect.type {|
val g : bool -> float# -> float
|}]

(* The field's sort is undetermined, so the value_kind stays conservative *)
let opaque (type a : any) (r : a t) = r
[%%expect.type {|
val opaque : ('a : any). 'a t -> 'a t
|}]

(* It is important that this is NOT Pintval or Pvariant with all-"constant"
   args, as any-refined-to-void is represented as a block rather than an
   immediate. *)
let containing_void (r : unit# t) = r
[%%expect.type {|
val containing_void : unit# t -> unit# t
|}]
