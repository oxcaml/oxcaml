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

(* BASIC POLYMORPHISM *)

let foo =
  let foo x = x in
  let x = ref 42 in
  let x = foo x in
  let (y @ contended) = ref !x in
  let _ = foo y in
  foo
[%%expect.type {|
val foo : '_weak1 -> '_weak1 @ [> aliased nonportable stateful dynamic]
|}]

let id x = x
[%%expect.type {|
val id : 'a @ [< 'm] -> 'a @ [> 'm]
|}]

let () =
  let x = ref 42 in
  let x = id x in
  let (y @ contended) = ref !x in
  let _ = id y in
  ()
[%%expect.type {|
|}]

(* instantiation [id] does not make it less polymorphic *)
let foo (x @ portable) = id x
let id' = id
[%%expect.type {|
val foo : 'a @ [< 'm & global portable] -> 'a @ [> 'm | dynamic]
val id' : 'a @ [< 'm] -> 'a @ [> 'm]
|}]

let foo (x @ nonportable) =
  let x = id' x in
  use_portable x
[%%expect.error {|
Line 3, characters 15-16:
3 |   use_portable x
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let bar (c @ unique) =
  use_unique (id c)
[%%expect.type {|
val bar : 'a @ [< global unique] -> unit @ [> dynamic]
|}]

let bar (c @ local) =
  let _ = use_unique (id c) in
  ()
[%%expect.type {|
val bar : 'a @ [< unique > local] -> unit @ 'm
|}]

let bar (x @ aliased) =
  let x = id x in
  let _ = use_unique x in
  ()
[%%expect.error {|
Line 3, characters 21-22:
3 |   let _ = use_unique x in
                         ^
Error: This value is "aliased" but is expected to be "unique".
|}]
[%%expect.type {|
|}]

let bar (x @ many) =
  let y @ once = x in
  let y = id y in
  (y, y)
[%%expect.error {|
Line 4, characters 6-7:
4 |   (y, y)
          ^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 4, characters 3-4:
4 |   (y, y)
       ^

|}]
[%%expect.type {|
|}]

(* the result of a mode polymorphic function can't be static *)
let foo (x @ static) =
  let x = id x in
  use_static x
[%%expect.error {|
Line 3, characters 13-14:
3 |   use_static x
                 ^
Error: This value is "dynamic"
         because function applications are always dynamic.
       However, the highlighted expression is expected to be "static".
|}]
[%%expect.type {|
|}]

(* mode polymorphism allows us to combine take combine the bounds of two
functions via joins *)
let f (x : string) = x
let g (x : string @ portable) = x
let which = function
  | false -> f
  | true -> g
[%%expect.type {|
val f :
  string @ [< 'm mod contended immutable] ->
  string @ [> 'm mod many portable forkable unyielding stateless]
val g :
  string @ [< 'm mod contended immutable & portable] ->
  string @ [> 'm mod many portable forkable unyielding stateless]
val which :
  bool @ 'm ->
  (string @ [< 'n mod contended immutable & portable] ->
   string @ [> 'n mod many portable forkable unyielding stateless]) @ [> aliased dynamic]
|}]

(* The least upper bound between portable and nonportable is nonportable *)
let foo (x @ portable) =
  let f = which true in
  use_portable (f x) (* x is weakened to nonportable before it's applied to f *)
[%%expect.type {|
val foo : string @ [< global portable] -> unit @ [> dynamic]
|}]

let foo (x @ portable) =
  let f = which false in
  use_global (f x) (* x is weakened to nonportable before it's applied to f *)
[%%expect.type {|
val foo : string @ [< global portable] -> unit @ [> dynamic]
|}]

(* mode variables used at some mode imposes a bound on them *)
let id x = use_portable x; x
[%%expect.type {|
val id : 'a @ [< 'm & many portable] -> 'a @ [> 'm | aliased]
|}]

let foo (x @ nonportable) =
  id x
[%%expect.error {|
Line 2, characters 5-6:
2 |   id x
         ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* but they remain polymorphic on the other axes *)

let foo (x @ contended) (y @ uncontended) =
  let x = id x in
  let y = id y in
  use_uncontended y; (* this use succeeds *)
  use_uncontended x (* this use fails *)
[%%expect.error {|
Line 5, characters 18-19:
5 |   use_uncontended x (* this use fails *)
                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* CLOSING OVER MODE VARIABLES *)
(* Basic closing-over behavior. See [currying.ml] for more intricate patterns *)

let close_over x = fun () -> x
[%%expect.type {|
val close_over : 'a @ [< 'm & global] -> unit @ 'n -> 'a @ [> 'm]
|}]

let foo (x @ portable) (y @ nonportable) =
  let const_x = close_over x in
  let const_y = close_over y in
  use_portable (const_x ());
  use_portable (const_y ())
[%%expect.error {|
Line 5, characters 15-27:
5 |   use_portable (const_y ())
                   ^^^^^^^^^^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let close_over x = fun () -> fun () -> x
[%%expect.type {|
val close_over :
  'a @ [< 'm & global] -> unit @ 'n -> unit @ 'o -> 'a @ [> 'm]
|}]

let foo (x @ portable) (y @ nonportable) =
  let const_x = close_over x in
  let const_y = close_over y in
  use_portable (const_x () ());
  use_portable (const_y () ())
[%%expect.error {|
Line 5, characters 15-30:
5 |   use_portable (const_y () ())
                   ^^^^^^^^^^^^^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* partially applying a nested closure similarly depends on input mode *)
let foo (x @ portable) =
  let const_x = close_over x in
  use_portable (const_x ())
[%%expect.type {|
val foo : 'a @ [< global portable] -> unit @ [> dynamic]
|}]

let foo (x @ portable) =
  use_portable (close_over x)
[%%expect.type {|
val foo : 'a @ [< global portable] -> unit @ [> dynamic]
|}]

(* MODE CROSSING *)

(* mode crossing is stronger than mode polymorphism *)
let foo (x : int @ portable) (y : int @ nonportable) =
  let x = id x in
  let y = id y in
  use_portable x;
  use_portable y
[%%expect.type {|
val foo : int @ [< portable] -> int @ [> nonportable] -> unit @ [> dynamic]
|}]

(* LOCAL AND MODE POLYMORPHISM *)

(* a function whose return does not allocate can be polymorphic over locality *)
let id x = x

let foo (x @ local) =
  let x = id x in
  use_global x
[%%expect.error {|
Line 5, characters 13-14:
5 |   use_global x
                 ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
val id : 'a @ [< 'm] -> 'a @ [> 'm]
|}]

(* if the return value is allocated, its locality is restricted to global *)
let some x = Some x

let foo (x @ local) =
  let x = some x in
  ()
[%%expect.error {|
Line 4, characters 15-16:
4 |   let x = some x in
                   ^
Error: This value is "local" to the parent region but is expected to be "global".
|}]
[%%expect.warn {|
Line 4, characters 6-7:
4 |   let x = some x in
          ^
Warning 26 [unused-var]: unused variable "x".
|}]
[%%expect.type {|
val some : 'a @ [< 'm & global] -> 'a option @ [> 'm]
|}]

(* unless there is an exclave_ *)
let some x = exclave_ (Some x)

let foo (x @ local) =
  let x = some x in
  use_global x
[%%expect.error {|
Line 5, characters 13-14:
5 |   use_global x
                 ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
val some : 'a @ [< 'm] -> 'a option @ [> 'm | local]
|}]

(* local values stay local through id_local - can't return without exclave_ *)
let id_local (x @ local) = x

let foo (x @ local) =
  let y = id_local x in
  y
[%%expect.error {|
Line 5, characters 2-3:
5 |   y
      ^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
|}]
[%%expect.type {|
val id_local : 'a @ [< 'm > local] -> 'a @ [> 'm | local]
|}]

(* with exclave_ it works *)
let foo (x @ local) = exclave_
  let y = id_local x in
  y
[%%expect.type {|
val foo : 'a @ [< 'm > local] -> 'a @ [> 'm | local dynamic]
|}]

(* MULTIPLE MODE AXES *)

(* Bounds can be imposed on multiple axes *)
let foo (x @ uncontended portable) =
  use_uncontended (id x);
  use_portable (id x)
[%%expect.type {|
val foo : 'a @ [< global many portable uncontended] -> unit @ [> dynamic]
|}]
