(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing -extension layout_poly_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

let use_uncontended (x @ uncontended) = ()
let use_portable (x @ portable) = ()
let use_unique (x @ unique) = ()
let use_static (x @ static) = ()
let use_global (x @ global) = ()
[%%expect.type {|
val use_uncontended : 'a @ [< uncontended] -> unit @ 'm
val use_portable : 'a @ [< portable] -> unit @ 'm
val use_unique : 'a @ [< unique] -> unit @ 'm
val use_static : 'a @ [< static] -> unit @ 'm
val use_global : 'a @ [< global] -> unit @ 'm
|}]

type 'a myref = { mutable i : 'a }
let alloc x = { i = x }
[%%expect.type {|
type 'a myref = { mutable i : 'a; }
val alloc :
  'a @ [< 'm mod aliased dynamic & global many forkable unyielding] ->
  'a myref @ [> 'm | nonportable stateful]
|}]

let store_local (x @ local) y = x.i <- y
[%%expect.type {|
val store_local :
  'a myref @ [< corrupted write > local] ->
  'a @ [< global many uncontended forkable unyielding read_write] ->
  unit @ 'm
|}]

let store_global (x @ global) y = x.i <- y
[%%expect.type {|
val store_global :
  'a myref @ [< global corrupted write] ->
  'a @ [< global many uncontended forkable unyielding read_write] ->
  unit @ 'm
|}]

let () =
  let (x @ local) = { i = "local" } in
  let (x' @ global) = { i = "global" } in
  store_local x "test";
  store_local x' "test";
  store_global x "should fail"
[%%expect.error {|
Line 6, characters 15-16:
6 |   store_global x "should fail"
                   ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* mutable fields are not polymorphic *)
let foo () =
  let x @ unique = alloc 42 in
  let z @ aliased = alloc 42 in
  let yunique = alloc x in
  let yaliased = alloc z in
  use_unique yunique.i;
  use_unique yaliased.i
[%%expect.error {|
Line 6, characters 13-22:
6 |   use_unique yunique.i;
                 ^^^^^^^^^
Error: This value is "aliased"
         because it is the field "i" (with some modality) of the record at line 6, characters 13-20.
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.warn {|
Line 5, characters 6-14:
5 |   let yaliased = alloc z in
          ^^^^^^^^
Warning 26 [unused-var]: unused variable "yaliased".
|}]
[%%expect.type {|
|}]

type 'a myrecord = { j : 'a }
let create x = { j = x }
[%%expect.type {|
type 'a myrecord = { j : 'a; }
val create : 'a @ [< 'm & global] -> 'a myrecord @ [> 'm]
|}]

(* but immutable fields are *)
let foo () =
  let x @ unique = create 42 in
  let z @ aliased = create 42 in
  let yunique = create x in
  let yaliased = create z in
  use_unique yunique.j;
  use_unique yaliased.j

[%%expect.error {|
Line 7, characters 13-23:
7 |   use_unique yaliased.j
                 ^^^^^^^^^^
Error: This value is "aliased"
         because it is the field "j" of the record at line 7, characters 13-21
         which is "aliased".
       However, the highlighted expression is expected to be "unique".
|}]
[%%expect.type {|
|}]

let foo () =
  use_portable (alloc (fun () -> ()))
[%%expect.error {|
Line 2, characters 15-37:
2 |   use_portable (alloc (fun () -> ()))
                   ^^^^^^^^^^^^^^^^^^^^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let foo (x @ local) = alloc x
[%%expect.error {|
Line 1, characters 28-29:
1 | let foo (x @ local) = alloc x
                                ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.type {|
|}]

let foo (x @ once) = alloc x
[%%expect.error {|
Line 1, characters 27-28:
1 | let foo (x @ once) = alloc x
                               ^
Error: This value is "once" but is expected to be "many".
|}]
[%%expect.type {|
|}]

let foo (x @ contended) = alloc x
[%%expect.type {|
val foo :
  'a @ [< 'm mod aliased dynamic & global many forkable unyielding > contended] ->
  'a myref @ [> 'm | nonportable contended stateful dynamic]
|}]
