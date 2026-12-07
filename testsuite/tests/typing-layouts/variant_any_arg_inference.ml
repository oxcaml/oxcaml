(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

(* Variable representation records and variants used in functions that don't
   constrain the sort variable *)

type ('a : any) t = A of 'a
[%%expect.type {|
type ('a : any) t = A of 'a
|}]

let g () =
  let f x =
    let t = A x in
    t
  in
  f #3.14
[%%expect.type {|
val g : unit -> float# t
|}]

(* This errors when split into separate toplevel statements, as [f]'s sort is
   defaulted after the first *)
let f x =
  let t = A x in
  t
[%%expect.type {|
val f : 'a -> 'a t
|}]

let _ = f #3.14
[%%expect.error {|
Line 1, characters 10-15:
1 | let _ = f #3.14
              ^^^^^
Error: This constant has type "float#" but an expression was expected of type
         "('a : value_or_null)"
       The layout of float# is float64
         because it is the unboxed version of the primitive type float.
       But the layout of float# must be a value layout
         because of the definition of f at lines 1-3, characters 6-3.
|}]

let h (A x : _ t) : float# = x
[%%expect.type {|
val h : float# t -> float#
|}]

type ('a : any) pair = P of 'a * int
[%%expect.type {|
type ('a : any) pair = P of 'a * int
|}]

let use () =
  let mk x = P (x, 1) in
  mk #3.14
[%%expect.type {|
val use : unit -> float# pair
|}]

let up () =
  let f x = A x in
  f #(1, "a")
[%%expect.type {|
val up : unit -> #(int * string) t
|}]

type ('a : any) r = { v : 'a; n : int }
[%%expect.type {|
type ('a : any) r = { v : 'a; n : int; }
|}]

let rec_mk () =
  let mk x = { v = x; n = 0 } in
  mk #3.14
[%%expect.type {|
val rec_mk : unit -> float# r
|}]

let rec_get (r : _ r) : float# = r.v
[%%expect.type {|
val rec_get : float# r -> float#
|}]

let rec_pat ({ v; n } : _ r) : float# =
  ignore n;
  v
[%%expect.type {|
val rec_pat : float# r -> float#
|}]
