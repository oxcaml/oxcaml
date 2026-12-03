(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing -extension layout_poly_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-mode-polymorphism/basic.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

let use_uncontended (x @ uncontended) = ()
[%%expect.type {|
val use_uncontended : 'a @ [< uncontended] -> unit @ 'm
|}]
let use_portable (x @ portable) = ()
[%%expect.type {|
val use_portable : 'a @ [< portable] -> unit @ 'm
|}]
let use_unique (x @ unique) = ()
[%%expect.type {|
val use_unique : 'a @ [< unique] -> unit @ 'm
|}]
let use_static (x @ static) = ()
[%%expect.type {|
val use_static : 'a @ [< static] -> unit @ 'm
|}]
let use_global (x @ global) = ()
[%%expect.type {|
val use_global : 'a @ [< global] -> unit @ 'm
|}]

let id x = x
[%%expect.type {|
val id : 'a @ [< 'm] -> 'a @ [> 'm]
|}]

let bar (x @ aliased) =
  let x = id x in
  let _ = use_unique x in
  ()
[%%expect.error {|
File "_", line 2, characters 21-22:
Error: This value is aliased but is expected to be unique.
|}]

(* mode polymorphism allows us to combine take combine the bounds of two
functions via joins *)
let f (x : string) = x
[%%expect.type {|
val f :
  string @ [< 'm mod contended immutable] ->
  string @ [> 'm mod many portable forkable unyielding stateless]
|}]
let g (x : string @ portable) = x
[%%expect.type {|
val g :
  string @ [< 'm mod contended immutable & portable] ->
  string @ [> 'm mod many portable forkable unyielding stateless]
|}]
let which = function
  | false -> f
  | true -> g
[%%expect.type {|
val which :
  bool @ 'm ->
  (string @ [< 'n mod contended immutable & portable] ->
   string @ [> 'n mod many portable forkable unyielding stateless]) @ [> aliased dynamic]
|}]

(* The least upper bound between portable and nonportable is nonportable *)
let foo (x @ portable) =
  let f = which true in
  use_portable (f x)
[%%expect.type {|
val foo : string @ [< global portable] -> unit @ [> dynamic]
|}]
