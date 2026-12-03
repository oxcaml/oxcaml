(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/any_in_record_variant.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* Test that an inline record is built with its constructor's tag rather than
   tag 0, when other non-constant constructors precede it *)
type ('a : any) tagged = Ia of 'a | Ib of { x : 'a; y : int }
[%%expect.type {|
type ('a : any) tagged = Ia of 'a | Ib of { x : 'a; y : int; }
|}]

(* Functional update of an inline record with [any] *)
let test (t : int tagged) =
  match t with
  | Ia _ -> t
  | Ib r -> Ib { r with x = r.x + 100 }
[%%expect.type {|
val test : int tagged -> int tagged
|}]

(* An [@@unboxed] inline record with an [any] field is still represented by
   its field *)
type ('a : any) ubx = U of { u : 'a } [@@unboxed]
[%%expect.type {|
type ('a : any) ubx = U of { u : 'a; } [@@unboxed]
|}]

let test = U { u = 42 }
[%%expect.type {|
val test : int ubx
|}]

(* Existential [any] fields: construction grounds the existential, but
   projection is rejected *)
type ebox = E : ('a : any). { v : 'a; k : int } -> ebox
[%%expect.type {|
type ebox = E : ('a : any). { v : 'a; k : int; } -> ebox
|}]

let b = E { v = 5; k = 1 }
[%%expect.type {|
val b : ebox
|}]
