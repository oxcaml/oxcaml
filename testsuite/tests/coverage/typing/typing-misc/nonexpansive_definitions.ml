(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/nonexpansive_definitions.ml, an expect test. *)

(* Definitions that can't have side effects are generalized (they are
   "nonexpansive"): their types below have no weak type variables. *)

(* A probe: see nonexpansive_probe.ml. *)

(* Unboxed records, including the fields kept by a functional update, and
   their projections. *)
type 'a ur = #{ ua : 'a; ub : int }
[%%expect.type {|
type 'a ur = #{ ua : 'a; ub : int; }
|}]
let f =
  let r = #{ ua = (fun x -> x); ub = 1 } in
  let r2 = #{ r with ub = 2 } in
  r2.#ua
[%%expect.type {|
val f : 'a -> 'a
|}]


(* Immediate objects whose fields are all nonexpansive. *)
let o = object initializer () method m : 'a. 'a -> 'a = fun x -> x end
[%%expect.type {|
val o : < m : 'a. 'a -> 'a >
|}]
let o = object
  constraint 'self = < m : 'a. 'a -> 'a; .. >
  method m = fun x -> x
end
[%%expect.type {|
val o : < m : 'a -> 'a >
|}]
let o = object [@@@attr] method m = fun x -> x end
[%%expect.type {|
val o : < m : 'a -> 'a >
|}]


(* Local modules whose items are all nonexpansive. *)
let f = let module M = struct module rec A : sig end = struct end end in fun x -> x
[%%expect.type {|
val f : 'a -> 'a
|}]
let f = let module M = struct exception E' = Not_found end in fun x -> x
[%%expect.type {|
val f : 'a -> 'a
|}]
type ext = ..
[%%expect.type {|
type ext = ..
|}]
type ext += Ex
[%%expect.type {|
type ext += Ex
|}]
let f = let module M = struct type ext += Ex' = Ex end in fun x -> x
[%%expect.type {|
val f : 'a -> 'a
|}]
let f = let module M = struct [@@@attr] end in fun x -> x
[%%expect.type {|
val f : 'a -> 'a
|}]
let f = let module M = struct kind_ k = value end in fun x -> x
[%%expect.warn {|
File "_", line 1, characters 30-45:
Warning 191 [unused-kind-declaration]: unused kind k.
|}]
[%%expect.type {|
val f : 'a -> 'a
|}]

