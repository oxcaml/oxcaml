(* TEST
 flags = "-extension layouts_alpha -dlambda -dno-unique-ids";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type ('a : any) t = { x : 'a; y : int }
[%%expect.type {|

type ('a : any) t = { x : 'a; y : int; }
|}]

let ints (r : int t) = r
[%%expect.type {|
val ints : int t -> int t
|}]

let floats (r : float t) = r
[%%expect.type {|
val floats : float t -> float t
|}]

let unboxed_floats (r : float# t) = r
[%%expect.type {|
val unboxed_floats : float# t -> float# t
|}]

let products (r : #(int * float#) t) = r
[%%expect.type {|
val products : #(int * float#) t -> #(int * float#) t
|}]

let voids (r : unit# t) = r
[%%expect.type {|
val voids : unit# t -> unit# t
|}]

let opaque (type a : any) (r : a t) = r
[%%expect.type {|
val opaque : ('a : any). 'a t -> 'a t
|}]

type ('a : any) single = { field : 'a }
[%%expect.type {|
type ('a : any) single = { field : 'a; }
|}]

(* Refining [any] to [float] does not produce a flat float record. *)
let boxed_floats (r : float single) = r
[%%expect.type {|
val boxed_floats : float single -> float single
|}]

let all_void (r : unit# single) = r
[%%expect.type {|
val all_void : unit# single -> unit# single
|}]

type ('a : any) mutable_record = { mutable field : 'a }
[%%expect.type {|
type ('a : any) mutable_record = { mutable field : 'a; }
|}]

let mutable_record (r : float# mutable_record) = r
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
[%%expect.type {|
val unboxed_record_or_null :
  int or_null unboxed_record -> int or_null unboxed_record
|}]

let unboxed_variant_or_null (v : int or_null unboxed_variant) = v
[%%expect.type {|
val unboxed_variant_or_null :
  int or_null unboxed_variant -> int or_null unboxed_variant
|}]

let unboxed_inline_or_null (v : int or_null unboxed_inline) =
  match v with V r -> r.f
[%%expect.type {|
val unboxed_inline_or_null : int or_null unboxed_inline -> int or_null
|}]

let unboxed_gadt_or_null (g : int or_null unboxed_gadt) = g
[%%expect.type {|
val unboxed_gadt_or_null :
  int or_null unboxed_gadt -> int or_null unboxed_gadt
|}]

let nested_unboxed_record_or_null
    (r : int or_null unboxed_record unboxed_record) = r
[%%expect.type {|
val nested_unboxed_record_or_null :
  int or_null unboxed_record unboxed_record ->
  int or_null unboxed_record unboxed_record
|}]

let unboxed_record_or_null_in_record (r : int or_null unboxed_record t t) = r
[%%expect.type {|
val unboxed_record_or_null_in_record :
  int or_null unboxed_record t t -> int or_null unboxed_record t t
|}]
