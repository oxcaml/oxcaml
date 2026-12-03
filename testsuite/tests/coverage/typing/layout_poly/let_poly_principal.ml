(* TEST
 flags = "-extension layout_poly_alpha -extension layouts_beta";
 flags += " -w -53";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/layout_poly/let_poly.ml (expect test), with -principal,
   as the expect tool also runs it: the items of it that reach code that no
   other test in stage 1 reaches, converted to oxpect. *)

external to_int8 : int8# -> int8 = "%tag_int8"
[%%expect.type {|
external to_int8 : int8# -> int8 = "%tag_int8"
|}]

(* [value] does constrain the layout *)
let poly_ f x = (x : (_ : value))
[%%expect.error {|
File "_", line 1, characters 10-11:
Error: This binding has no layout variables, so poly_ has no effect.
       Consider using a regular let instead.
|}]

(* [rec] prevents layout polymorphism, even for fake recursion (no
   self-reference). *)
let rec poly_ f _ x = x
[%%expect.warn {|
File "_", line 1, characters 14-15:
Warning 218: poly_ has no effect in recursive bindings, which do not support layout polymorphism. Consider using a regular let rec instead.
|}]

(* either all poly, or none poly. *)
let rec poly_ f x = g x
and g x = f x
[%%expect.error {|
File "_", line 1, characters 0-13:
Error: All bindings in a let must be either all poly_ or all non-poly_
|}]
type ('a : any) t = { mutable x : 'a ; y : int }
[%%expect.type {|
type ('a : any) t = { mutable x : 'a; y : int; }
|}]
external[@layout_poly] get_ptr : ('a : value_or_null) ('b : any). #('a * ('a, 'b) idx_mut) -> 'b = "%unsafe_get_ptr"
[%%expect.type {|
external get_ptr : 'a ('b : any). #('a * ('a, 'b) idx_mut) -> 'b
  = "%unsafe_get_ptr" [@@layout_poly]
|}]

let poly_get_set_ptr =
  let[@inline never] poly_ get_x r = get_ptr #(r, (.x)) in
  let[@inline never] poly_ set_x r v = set_ptr #(r, (.x)) v in
  let r1 = { x = 42 ; y = 3 } in
  let r2 = { x = #42.5 ; y = 3 } in
  let a = get_x r1 in
  let b = get_x r2 |> to_float in
  assert (a = 42 && b = 42.5);
  set_x r1 43;
  set_x r2 #43.5;
  let a = get_x r1 in
  let b = get_x r2 |> to_float in
  assert (a = 43 && b = 43.5);
  ()
[%%expect.warn {|
File "_", line 1, characters 27-32:
Warning 26 [unused-var]: unused variable get_x.
File "_", line 2, characters 27-32:
Warning 26 [unused-var]: unused variable set_x.
|}]
[%%expect.error {|
File "_", line 2, characters 39-46:
Error: Unbound value set_ptr
Hint:   Did you mean get_ptr?
|}]
