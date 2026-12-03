(* TEST
 flags = "-extension layouts_beta";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/mixed_record_field_projection.ml, an expect test. *)

(* Projecting fields of records with unboxed fields: a [float] field of a
   [@@flatten_floats] record is stored unboxed and boxed when projected, and
   fields can have an addressable kind. *)

type t = { x : float; y : float# } [@@flatten_floats]
[%%expect.type {|
type t = { x : float; y : float#; }
|}]
let get_x (r : t) = r.x
[%%expect.type {|
val get_x : t -> float
|}]


module F64a : sig
  type t : float64 addressable
end = struct
  type t : float64 addressable
end
[%%expect.type {|
module F64a : sig type t : float64 addressable end
|}]
type ('a : float64 addressable) r = { fa : 'a; s : string }
[%%expect.type {|
type ('a : float64 addressable) r = { fa : 'a; s : string; }
|}]
let get_fa (r : F64a.t r) = r.fa
[%%expect.type {|
val get_fa : F64a.t r -> F64a.t
|}]

