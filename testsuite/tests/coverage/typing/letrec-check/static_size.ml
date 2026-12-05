(* TEST
 flags = "-extension-universe alpha";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/letrec-check/static_size.ml, an expect test. *)

(* A recursive definition whose size is not known statically cannot use the
   variables it defines at all, not even under a function. Each definition
   below uses [x] only under [fun () -> x], so it is accepted exactly when the
   size of its result is known statically. *)

(* The size of [let mutable ... in e] is that of [e]. *)
let rec x = let mutable n = 0 in n <- 1; let _ = fun () -> x in [n]
[%%expect.type {|
val x : int list @@ stateless
|}]


(* Assigning a mutable variable returns [()], of known size. *)
let rec x = let mutable n = 0 in let _ = fun () -> x in n <- 1
[%%expect.warn {|
File "_", line 1, characters 24-25:
Warning 26 [unused-var]: variable n was mutated but never used.
|}]
[%%expect.type {|
val x : unit @@ stateless
|}]


(* Reading a mutable variable is considered to be of known size. *)
(* CR-someday: but compiling such a definition fails with "Fatal error: letrec:
   No size found for Static binding", so we only type-check it here. *)
module type S = module type of struct
  let rec x = let mutable n = [] in n <- [1]; let _ = fun () -> x in n
end
[%%expect.type {|
module type S = sig val x : int list @@ stateless end
|}]


(* A record of unboxed floats represented as a float array is built by a
   primitive that unboxes its fields: its size is not known statically. *)
type ufr = { a : float#; b : float# } [@@represent_as_float_array]
[%%expect.type {|
type ufr = { a : float#; b : float#; }
|}]
let rec r = let _ = fun () -> r in { a = #1.0; b = #2.0 }
[%%expect.error {|
File "_", line 1, characters 12-57:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* A one-field unboxed record is represented as its field: it has the size
   of the field. *)
type one = #{ o : int list }
[%%expect.type {|
type one = #{ o : int list; }
|}]
let rec x = let _ = fun () -> x in #{ o = [1] }
[%%expect.type {|
val x : one @@ stateless
|}]


let rec x =
  let _ = fun () -> x in #{ o = if Sys.opaque_identity true then [1] else [] }
[%%expect.error {|
File "_", line 1, characters 2-78:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Unboxed values cannot be recursively defined, but they can be bound
   locally in a recursive definition. *)
type two = #{ p : int; q : int }
[%%expect.type {|
type two = #{ p : int; q : int; }
|}]
let rec x =
  let _y = #{ p = 1; q = 2 } and _z = #(1, 2) and _u = #() and _b = #true in
  let _ = fun () -> x in [1]
[%%expect.type {|
val x : int list @@ stateless
|}]


(* [%src_pos] is a constant. *)
let f () = let rec x = let _ = fun () -> x in [%src_pos] in x.pos_lnum
[%%expect.type {|
val f : unit -> int
|}]


(* Probes return [()] and [%probe_is_enabled] a boolean. Probes are only
   compiled natively, so we only type-check them. *)
module type S = module type of struct
  let rec x = let _ = fun () -> x in [%probe "p" ()]
  let rec y = let _ = fun () -> y in [%probe_is_enabled "p"]
end
[%%expect.type {|
module type S = sig val x : unit @@ stateless val y : bool @@ stateless end
|}]


(* The size of an overwritten block is not known statically. *)
type r = { a : string; b : string }
[%%expect.type {|
type r = { a : string; b : string; }
|}]
let f (r : r @ unique) =
  let rec x = let _ = fun () -> x in overwrite_ r with { a = "foo" } in x
[%%expect.error {|
File "_", line 1, characters 14-68:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* Overwriting is not compiled yet, so we only type-check this one: an
   overwrite that doesn't use the variables being defined is allowed. *)
module type S = module type of struct
  let f (r : r @ unique) =
    let rec x = overwrite_ r with { a = "foo"; b = _ } in x
end
[%%expect.type {|
module type S = sig val f : r @ unique -> r @@ stateless end
|}]


(* Packed modules have the size of the module. *)
module type T = sig val v : int end
[%%expect.type {|
module type T = sig val v : int end
|}]
module type F = functor (X : T) -> T
[%%expect.type {|
module type F = functor (X : T) -> T
|}]
module N = struct let v = 1 end
[%%expect.type {|
module N : sig val v : int end
|}]
module App (X : T) = struct let v = X.v end
[%%expect.type {|
module App : functor (X : T) -> sig val v : int end
|}]
module Gen () = struct let v = 1 end
[%%expect.type {|
module Gen : functor () -> sig val v : int end
|}]

(* A structure, also through a local module, or a functor (coerced or not),
   has a known size. *)
let rec x =
  let _ = fun () -> x in
  let module M : T = struct let v = 1 end in
  (module M : T)
[%%expect.type {|
val x : (module T) @@ stateless
|}]


let rec x = let _ = fun () -> x in (module (functor (X : T) -> X) : F)
[%%expect.type {|
val x : (module F) @@ stateless
|}]


let rec x =
  let _ = fun () -> x in
  (module (functor (X : T) -> struct let v = 1 let w = 2 end) : F)
[%%expect.type {|
val x : (module F)
|}]


(* A module defined outside the recursive definition, or the result of
   applying a functor, does not. *)
let rec x = let _ = fun () -> x in (module App : F)
[%%expect.error {|
File "_", line 1, characters 12-51:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let _ = fun () -> x in (module App(N) : T)
[%%expect.error {|
File "_", line 1, characters 12-54:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


let rec x = let _ = fun () -> x in (module Gen () : T)
[%%expect.error {|
File "_", line 1, characters 12-54:
Error: This kind of expression is not allowed as right-hand side of let rec
|}]


(* CR-someday: packing a local alias of an outer module should be rejected
   (the size of [N] is not known), not crash the compiler. *)
(* Moved to static_size_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

