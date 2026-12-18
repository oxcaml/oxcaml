(* TEST
 flags = "-extension layouts_alpha -dlambda -dno-unique-ids";
 expect;
*)

type ('a : any) t = { x : 'a; y : int }
[%%expect{|
0
type ('a : any) t = { x : 'a; y : int; }
|}]

let ints (r : int t) = r
[%%expect{|
(let
  (ints =
     (function {nlocal = 0}
       r[value<(consts ()) (non_consts ([0: value<int>, value<int>]))>]
       : (consts ()) (non_consts ([0: value<int>, value<int>])) r))
  (apply (field_imm 1 (global Toploop!)) "ints" ints))
val ints : int t -> int t = <fun>
|}]

let floats (r : float t) = r
[%%expect{|
(let
  (floats =
     (function {nlocal = 0}
       r[value<(consts ()) (non_consts ([0: value<float>, value<int>]))>]
       : (consts ()) (non_consts ([0: value<float>, value<int>])) r))
  (apply (field_imm 1 (global Toploop!)) "floats" floats))
val floats : float t -> float t = <fun>
|}]

let unboxed_floats (r : float# t) = r
[%%expect{|
(let
  (unboxed_floats =
     (function {nlocal = 0}
       r[value<
          (consts ()) (non_consts ([0: addressable float64, value<int>]))>]
       : (consts ()) (non_consts ([0: addressable float64, value<int>])) r))
  (apply (field_imm 1 (global Toploop!)) "unboxed_floats" unboxed_floats))
val unboxed_floats : float# t -> float# t = <fun>
|}]

let products (r : #(int * float#) t) = r
[%%expect{|
(let
  (products =
     (function {nlocal = 0}
       r[value<
          (consts ())
           (non_consts ([0: product (value<int>, addressable float64),
                         value<int>]))>]
       : (consts ())
          (non_consts ([0: product (value<int>, addressable float64),
                        value<int>]))
       r))
  (apply (field_imm 1 (global Toploop!)) "products" products))
val products : #(int * float#) t -> #(int * float#) t = <fun>
|}]

let voids (r : unit# t) = r
[%%expect{|
(let
  (voids =
     (function {nlocal = 0}
       r[value<(consts ()) (non_consts ([0: addressable void, value<int>]))>]
       : (consts ()) (non_consts ([0: addressable void, value<int>])) r))
  (apply (field_imm 1 (global Toploop!)) "voids" voids))
val voids : unit# t -> unit# t = <fun>
|}]

let opaque (type a : any) (r : a t) = r
[%%expect{|
(let
  (opaque =
     (function {nlocal = 0} r[value<(consts ()) (non_consts ([0: ?]))>]
       : (consts ()) (non_consts ([0: ?])) r))
  (apply (field_imm 1 (global Toploop!)) "opaque" opaque))
val opaque : ('a : any). 'a t -> 'a t = <fun>
|}]

type ('a : any) single = { field : 'a }
[%%expect{|
0
type ('a : any) single = { field : 'a; }
|}]

(* Refining [any] to [float] does not produce a flat float record. *)
let boxed_floats (r : float single) = r
[%%expect{|
(let
  (boxed_floats =
     (function {nlocal = 0}
       r[value<(consts ()) (non_consts ([0: value<float>]))>]
       : (consts ()) (non_consts ([0: value<float>])) r))
  (apply (field_imm 1 (global Toploop!)) "boxed_floats" boxed_floats))
val boxed_floats : float single -> float single = <fun>
|}]

let all_void (r : unit# single) = r
[%%expect{|
(let
  (all_void =
     (function {nlocal = 0}
       r[value<(consts ()) (non_consts ([0: addressable void]))>]
       : (consts ()) (non_consts ([0: addressable void])) r))
  (apply (field_imm 1 (global Toploop!)) "all_void" all_void))
val all_void : unit# single -> unit# single = <fun>
|}]

type ('a : any) mutable_record = { mutable field : 'a }
[%%expect{|
0
type ('a : any) mutable_record = { mutable field : 'a; }
|}]

let mutable_record (r : float# mutable_record) = r
[%%expect{|
(let (mutable_record = (function {nlocal = 0} r r))
  (apply (field_imm 1 (global Toploop!)) "mutable_record" mutable_record))
val mutable_record : float# mutable_record -> float# mutable_record = <fun>
|}]

type ('a : any) inline = A | B of { x : 'a; y : int }
[%%expect{|
0
type ('a : any) inline = A | B of { x : 'a; y : int; }
|}]

(* This match makes it so [r]'s lambda expression isn't equivalent to either
   [v] or [w]'s, so we can see its value kind in the simplified lambda. *)
let either (v : float# inline) (w : float# inline) =
  match v, w with
  | B r, _ | _, B r -> r.y
  | A, A -> 0
[%%expect{|
(let
  (either =
     (function {nlocal = 0}
       v[value<(consts (0)) (non_consts ([0: float64, value<int>]))>]
       w[value<(consts (0)) (non_consts ([0: float64, value<int>]))>] : int
       (catch (if v (exit 11 v) (if w (exit 11 w) 0))
        with (11 r[value<(consts ()) (non_consts ([0: float64, value<int>]))>])
         (mixedfield 1  (float64,value<int>) r))))
  (apply (field_imm 1 (global Toploop!)) "either" either))
val either : float# inline -> float# inline -> int = <fun>
|}]

(* [scrape_ty] stops at an [or_null], so [value_kind] sees the [@@unboxed]
   types around it. *)
type ('a : any) unboxed_record = { field : 'a } [@@unboxed]
type ('a : any) unboxed_variant = U of 'a [@@unboxed]
type ('a : any) unboxed_inline = V of { f : 'a } [@@unboxed]
type ('a : any) unboxed_gadt = G : ('b : any). 'b -> 'b unboxed_gadt [@@unboxed]
[%%expect{|
0
type ('a : any) unboxed_record = { field : 'a; } [@@unboxed]
0
type ('a : any) unboxed_variant = U of 'a [@@unboxed]
0
type ('a : any) unboxed_inline = V of { f : 'a; } [@@unboxed]
0
type ('a : any) unboxed_gadt = G : ('b : any). 'b -> 'b unboxed_gadt [@@unboxed]
|}]

let unboxed_record_or_null (r : int or_null unboxed_record) = r
[%%expect{|
(let (unboxed_record_or_null = (function {nlocal = 0} r? r))
  (apply (field_imm 1 (global Toploop!)) "unboxed_record_or_null"
    unboxed_record_or_null))
val unboxed_record_or_null :
  int or_null unboxed_record -> int or_null unboxed_record = <fun>
|}]

let unboxed_variant_or_null (v : int or_null unboxed_variant) = v
[%%expect{|
(let (unboxed_variant_or_null = (function {nlocal = 0} v? v))
  (apply (field_imm 1 (global Toploop!)) "unboxed_variant_or_null"
    unboxed_variant_or_null))
val unboxed_variant_or_null :
  int or_null unboxed_variant -> int or_null unboxed_variant = <fun>
|}]

let unboxed_inline_or_null (v : int or_null unboxed_inline) =
  match v with V r -> r.f
[%%expect{|
(let (unboxed_inline_or_null = (function {nlocal = 0} v? v))
  (apply (field_imm 1 (global Toploop!)) "unboxed_inline_or_null"
    unboxed_inline_or_null))
val unboxed_inline_or_null : int or_null unboxed_inline -> int or_null =
  <fun>
|}]

let unboxed_gadt_or_null (g : int or_null unboxed_gadt) = g
[%%expect{|
(let (unboxed_gadt_or_null = (function {nlocal = 0} g? g))
  (apply (field_imm 1 (global Toploop!)) "unboxed_gadt_or_null"
    unboxed_gadt_or_null))
val unboxed_gadt_or_null :
  int or_null unboxed_gadt -> int or_null unboxed_gadt = <fun>
|}]

let nested_unboxed_record_or_null
    (r : int or_null unboxed_record unboxed_record) = r
[%%expect{|
(let (nested_unboxed_record_or_null = (function {nlocal = 0} r? r))
  (apply (field_imm 1 (global Toploop!)) "nested_unboxed_record_or_null"
    nested_unboxed_record_or_null))
val nested_unboxed_record_or_null :
  int or_null unboxed_record unboxed_record ->
  int or_null unboxed_record unboxed_record = <fun>
|}]

let unboxed_record_or_null_in_record (r : int or_null unboxed_record t t) = r
[%%expect{|
(let
  (unboxed_record_or_null_in_record =
     (function {nlocal = 0}
       r[value<
          (consts ())
           (non_consts ([0:
                         value<(consts ()) (non_consts ([0: ?, value<int>]))>,
                         value<int>]))>]
       : (consts ())
          (non_consts ([0:
                        value<(consts ()) (non_consts ([0: ?, value<int>]))>,
                        value<int>]))
       r))
  (apply (field_imm 1 (global Toploop!)) "unboxed_record_or_null_in_record"
    unboxed_record_or_null_in_record))
val unboxed_record_or_null_in_record :
  int or_null unboxed_record t t -> int or_null unboxed_record t t = <fun>
|}]
