(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/value_kind_any_record.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type ('a : any) t = { x : 'a; y : int }
[%%expect.type {|
type ('a : any) t = { x : 'a; y : int; }
|}]

let opaque (type a : any) (r : a t) = r
[%%expect.type {|
val opaque : ('a : any). 'a t -> 'a t
|}]
[%%expect.lambda {|
opaque =
  (function {nlocal = 0} r[value<(consts ()) (non_consts ([0: ?]))>]
    : (consts ()) (non_consts ([0: ?])) r)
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
[%%expect.lambda {|
either =
  (function {nlocal = 0}
    v[value<(consts (0)) (non_consts ([0: float64, value<int>]))>]
    w[value<(consts (0)) (non_consts ([0: float64, value<int>]))>] : int
    (catch (if (isint v) (if (isint w) 0 (exit 2 w)) (exit 2 v))
     with (2 r[value<(consts ()) (non_consts ([0: float64, value<int>]))>])
      (mixedfield 1  (float64,value<int>) r)))
|}]
