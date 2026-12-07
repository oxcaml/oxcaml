(* TEST
 flags = "-extension layouts_alpha -dlambda -dno-unique-ids";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a : any) t = { x : 'a; y : int }
[%%expect.type {|
type ('a : any) t = { x : 'a; y : int; }
|}]

let ints (r : int t) = r
[%%expect.lambda {|
ints =
  (function {nlocal = 0}
    r[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
    : (consts ()) (non_consts ([0: value<int>, value<int>])) r)
|}]
[%%expect.type {|
val ints : int t -> int t
|}]

let floats (r : float t) = r
[%%expect.lambda {|
floats =
  (function {nlocal = 0}
    r[value<(consts ()) (non_consts ([0: value<float>, value<int>]))>]
    : (consts ()) (non_consts ([0: value<float>, value<int>])) r)
|}]
[%%expect.type {|
val floats : float t -> float t
|}]

let unboxed_floats (r : float# t) = r
[%%expect.lambda {|
unboxed_floats =
  (function {nlocal = 0}
    r[value<(consts ()) (non_consts ([0: float64, value<int>]))>]
    : (consts ()) (non_consts ([0: float64, value<int>])) r)
|}]
[%%expect.type {|
val unboxed_floats : float# t -> float# t
|}]

let products (r : #(int * float#) t) = r
[%%expect.lambda {|
products =
  (function {nlocal = 0}
    r[value<
       (consts ())
        (non_consts ([0: product value<int>, float64, value<int>]))>]
    : (consts ()) (non_consts ([0: product value<int>, float64, value<int>]))
    r)
|}]
[%%expect.type {|
val products : #(int * float#) t -> #(int * float#) t
|}]

let voids (r : unit# t) = r
[%%expect.lambda {|
voids =
  (function {nlocal = 0}
    r[value<(consts ()) (non_consts ([0: void, value<int>]))>]
    : (consts ()) (non_consts ([0: void, value<int>])) r)
|}]
[%%expect.type {|
val voids : unit# t -> unit# t
|}]

let opaque (type a : any) (r : a t) = r
[%%expect.lambda {|
opaque =
  (function {nlocal = 0} r[value<(consts ()) (non_consts ([0: ?]))>]
    : (consts ()) (non_consts ([0: ?])) r)
|}]
[%%expect.type {|
val opaque : ('a : any). 'a t -> 'a t
|}]

type ('a : any) single = { field : 'a }
[%%expect.type {|
type ('a : any) single = { field : 'a; }
|}]

(* Refining [any] to [float] does not produce a flat float record. *)
let boxed_floats (r : float single) = r
[%%expect.lambda {|
boxed_floats =
  (function {nlocal = 0}
    r[value<(consts ()) (non_consts ([0: value<float>]))>]
    : (consts ()) (non_consts ([0: value<float>])) r)
|}]
[%%expect.type {|
val boxed_floats : float single -> float single
|}]

let all_void (r : unit# single) = r
[%%expect.lambda {|
all_void =
  (function {nlocal = 0} r[value<(consts ()) (non_consts ([0: void]))>]
    : (consts ()) (non_consts ([0: void])) r)
|}]
[%%expect.type {|
val all_void : unit# single -> unit# single
|}]

type ('a : any) mutable_record = { mutable field : 'a }
[%%expect.type {|
type ('a : any) mutable_record = { mutable field : 'a; }
|}]

let mutable_record (r : float# mutable_record) = r
[%%expect.lambda {|
mutable_record = (function {nlocal = 0} r r)
|}]
[%%expect.type {|
val mutable_record : float# mutable_record -> float# mutable_record
|}]

type ('a : any) inline = A | B of { x : 'a; y : int }
[%%expect.type {|
type ('a : any) inline = A | B of { x : 'a; y : int; }
|}]

(* This match makes it so [r]'s lambda expression isn't equivalent to either
   [v] or [w]'s, so we can see its value kind in the simplified lambda. *)
let either (v : float# inline) (w : float# inline) =
  match v, w with
  | B r, _ | _, B r -> r.y
  | A, A -> 0
[%%expect.lambda {|
either =
  (function {nlocal = 0}
    v[value<(consts (0)) (non_consts ([0: float64, value<int>]))>]
    w[value<(consts (0)) (non_consts ([0: float64, value<int>]))>] : int
    (catch (if (isint v) (if (isint w) 0 (exit 9 w)) (exit 9 v))
     with (9 r[value<(consts ()) (non_consts ([0: float64, value<int>]))>])
      (mixedfield 1  (float64,value<int>) r)))
|}]
[%%expect.type {|
val either : float# inline -> float# inline -> int
|}]

(* [scrape_ty] stops at an [or_null], so [value_kind] sees the [@@unboxed]
   types around it. *)
type ('a : any) unboxed_record = { field : 'a } [@@unboxed]
type ('a : any) unboxed_variant = U of 'a [@@unboxed]
type ('a : any) unboxed_inline = V of { f : 'a } [@@unboxed]
type ('a : any) unboxed_gadt = G : ('b : any). 'b -> 'b unboxed_gadt [@@unboxed]
[%%expect.type {|
type ('a : any) unboxed_record = { field : 'a; } [@@unboxed]
type ('a : any) unboxed_variant = U of 'a [@@unboxed]
type ('a : any) unboxed_inline = V of { f : 'a; } [@@unboxed]
type ('a : any) unboxed_gadt = G : ('b : any). 'b -> 'b unboxed_gadt [@@unboxed]
|}]

let unboxed_record_or_null (r : int or_null unboxed_record) = r
[%%expect.lambda {|
unboxed_record_or_null = (function {nlocal = 0} r? r)
|}]
[%%expect.type {|
val unboxed_record_or_null :
  int or_null unboxed_record -> int or_null unboxed_record
|}]

let unboxed_variant_or_null (v : int or_null unboxed_variant) = v
[%%expect.lambda {|
unboxed_variant_or_null = (function {nlocal = 0} v? v)
|}]
[%%expect.type {|
val unboxed_variant_or_null :
  int or_null unboxed_variant -> int or_null unboxed_variant
|}]

let unboxed_inline_or_null (v : int or_null unboxed_inline) =
  match v with V r -> r.f
[%%expect.lambda {|
unboxed_inline_or_null = (function {nlocal = 0} v? v)
|}]
[%%expect.type {|
val unboxed_inline_or_null : int or_null unboxed_inline -> int or_null
|}]

let unboxed_gadt_or_null (g : int or_null unboxed_gadt) = g
[%%expect.lambda {|
unboxed_gadt_or_null = (function {nlocal = 0} g? g)
|}]
[%%expect.type {|
val unboxed_gadt_or_null :
  int or_null unboxed_gadt -> int or_null unboxed_gadt
|}]

let nested_unboxed_record_or_null
    (r : int or_null unboxed_record unboxed_record) = r
[%%expect.lambda {|
nested_unboxed_record_or_null = (function {nlocal = 0} r? r)
|}]
[%%expect.type {|
val nested_unboxed_record_or_null :
  int or_null unboxed_record unboxed_record ->
  int or_null unboxed_record unboxed_record
|}]

let unboxed_record_or_null_in_record (r : int or_null unboxed_record t t) = r
[%%expect.lambda {|
unboxed_record_or_null_in_record =
  (function {nlocal = 0}
    r[value<
       (consts ())
        (non_consts ([0:
                      value<(consts ()) (non_consts ([0: ?, value<int>]))>,
                      value<int>]))>]
    : (consts ())
       (non_consts ([0: value<(consts ()) (non_consts ([0: ?, value<int>]))>,
                     value<int>]))
    r)
|}]
[%%expect.type {|
val unboxed_record_or_null_in_record :
  int or_null unboxed_record t t -> int or_null unboxed_record t t
|}]
