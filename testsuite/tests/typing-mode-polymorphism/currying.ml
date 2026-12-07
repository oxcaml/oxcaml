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

(* [fst] is the K-combinator and displays an interesting bi-directional dependency
  between the curry mode, the argument, and the inner return

  Its signature should look like the following:

    val fst : 'a @ [< 'm & global] -> ('b @ 'n -> 'a @ [> 'm]) @ [> close('m)]

  Where close('m) refers to the meet between the comonadic parts of 'm and the
  monadic part 'm, taken to its dual comonadic counterpart. Note that 'm describes
  an upper bound in the argument, and a lower bound on the inner return.

  Because of partial application, the inner closure needs to be allocated somewhere. The
  default is to heap-allocate it, hence the global restriction on the first parameter.
*)

let fst x y = x
[%%expect.type {|
val fst : 'a @ [< 'm] -> 'b @ 'n -> 'a @ [> 'm]
|}]

(* n-ary functions will impose locality bounds on arguments, since the middle end
  must know where to allocate closures of partially applied functions *)

let foo =
  let cglobal = "global" in
  let clocal @ local = "local" in
  let _ = fst cglobal in
  let _ = fst clocal in
  ()
[%%expect.warn {|
Line 4, characters 10-21:
4 |   let _ = fst cglobal in
              ^^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.

Line 5, characters 10-20:
5 |   let _ = fst clocal in
              ^^^^^^^^^^
Warning 5 [ignored-partial-application]: this function application is partial,
  maybe some arguments are missing.
|}]
[%%expect.type {|
val foo : unit
|}]

let bar (x @ once) =
  fst x
[%%expect.error {|
Line 2, characters 2-7:
2 |   fst x
      ^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
Hint: This is a partial application
      Adding 1 more argument may make the value non-local
|}]
[%%expect.type {|
|}]

let bar (x @ unique) =
  let x = fst x () in
  use_unique x
[%%expect.type {|
val bar : 'a @ [< global unique] -> unit @ [> dynamic]
|}]

(* Uniqueness is not broken in an n-ary function if it is used uniquely in the body *)
type box = { mutable x : int }

let check_tuple x y z =
  let m = match x, y, z with | p, q, r -> use_unique p in
  m, y, y
[%%expect.type {|
type box = { mutable x : int; }
val check_tuple :
  'a @ [< global unique] ->
  'b @ [< 'm & global many] ->
  'c @ 'n -> unit * 'b * 'b @ [> 'm | aliased dynamic]
|}]

let foo () =
  let (x @ unique) = { x = 0 } in
  let f = check_tuple x () in
  (f (), f ())
[%%expect.error {|
Line 4, characters 9-10:
4 |   (f (), f ())
             ^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 4, characters 3-4:
4 |   (f (), f ())
       ^

|}]
[%%expect.type {|
|}]

(* The returned closure is nonportable *)

let () =
  let c = ref 42 in
  let f = fun () -> !c in
  let bar1 = fst f in
  let _ : (unit -> unit) @ portable = fun () -> let _ = bar1 () in () in
  ()
[%%expect.error {|
Line 5, characters 56-60:
5 |   let _ : (unit -> unit) @ portable = fun () -> let _ = bar1 () in () in
                                                            ^^^^
Error: The value "bar1" is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at line 5, characters 38-69
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

let many_arguments x y z s t = y
[%%expect.type {|
val many_arguments :
  'a @ [< global] ->
  'b @ [< 'm & global] ->
  'c @ [< global] -> 'd @ [< global] -> 'e @ 'n -> 'b @ [> 'm]
|}]

let foo (x @ portable) (y @ uncontended) =
  let y = many_arguments x y () () () in
  use_uncontended y
[%%expect.type {|
val foo :
  'a @ [< past('m) & global portable] ->
  ('b @ [< global uncontended] -> unit @ [> dynamic]) @ [> past('m) | local]
|}]

let foo (x @ portable) (y @ uncontended) =
  let f = many_arguments x y in
  use_portable f
[%%expect.type {|
val foo :
  'a @ [< past('m) & global portable] ->
  ('b @ [< global portable uncontended] -> unit @ [> dynamic]) @ [> past('m) | local]
|}]

let foo (x @ portable) (y @ nonportable) =
  let f = many_arguments x y in
  use_portable f
[%%expect.error {|
Line 3, characters 15-16:
3 |   use_portable f
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let foo (x @ global) (y @ nonportable) =
  let f = many_arguments x y in
  let g = f () in
  use_portable g
[%%expect.error {|
Line 4, characters 15-16:
4 |   use_portable g
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let foo =
  let x @ global = "local" in
  let y @ global = "global" in
  let f = many_arguments x y in
  use_global f
[%%expect.type {|
val foo : unit
|}]


(* Let's eta-expand [fst] *)

let fst x = fun y -> x
[%%expect.type {|
val fst : 'a @ [< 'm & global] -> 'b @ 'n -> 'a @ [> 'm]
|}]

(* x is < global as before *)
let () =
  let c @ local = ref 42 in
  fst c
[%%expect.error {|
Line 3, characters 6-7:
3 |   fst c
          ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

(* once argument yields a once closure *)
let bar (x @ once) =
  let x = (fst x) in
  (x, x)
[%%expect.error {|
Line 3, characters 6-7:
3 |   (x, x)
          ^
Error: This value is used here,
       but it is defined as once and is also being used at:
Line 3, characters 3-4:
3 |   (x, x)
       ^

|}]
[%%expect.type {|
|}]

(* unique argument yields unique and once result *)
let bar (x @ unique) =
  let x = fst x in
  use_unique x
[%%expect.type {|
val bar : 'a @ [< global unique] -> unit @ [> dynamic]
|}]

let bar (x @ unique) =
  let x = fst x in
  let (f, g) = (x, x) in
  use_unique (f ());
  use_unique (g ())
[%%expect.error {|
Line 5, characters 14-15:
5 |   use_unique (g ())
                  ^
Error: This value is used here,
       but it is defined as once and has already been used at:
Line 4, characters 14-15:
4 |   use_unique (f ());
                  ^

|}]
[%%expect.type {|
|}]

(* returned value matches input portability *)
let var (x @ portable) =
  let x = fst x () in
  use_portable x
[%%expect.type {|
val var : 'a @ [< global portable] -> unit @ [> dynamic]
|}]
let var (x @ nonportable) =
  let x = fst x () in
  use_portable x
[%%expect.error {|
Line 3, characters 15-16:
3 |   use_portable x
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* returned value matches input contention *)
let var (x @ uncontended) =
  let x = fst x () in
  use_uncontended x
[%%expect.type {|
val var : 'a @ [< global uncontended] -> unit @ [> dynamic]
|}]
let var (x @ contended) =
  let x = fst x () in
  use_uncontended x
[%%expect.error {|
Line 3, characters 18-19:
3 |   use_uncontended x
                      ^
Error: This value is "contended" but is expected to be "uncontended".
|}]
[%%expect.type {|
|}]

(* The returned closure is nonportable *)
let () =
  let c = ref 42 in
  let f = fun () -> !c in
  let bar1 = fst f in
  let _ : (unit -> unit) @ portable = fun () -> let _ = bar1 () in () in
  ()
[%%expect.error {|
Line 5, characters 56-60:
5 |   let _ : (unit -> unit) @ portable = fun () -> let _ = bar1 () in () in
                                                            ^^^^
Error: The value "bar1" is "nonportable"
       but is expected to be "portable"
         because it is used inside the function at line 5, characters 38-69
         which is expected to be "portable".
|}]
[%%expect.type {|
|}]

(* deeply nested closures should still propagate modes *)
let nest x = fun () -> fun () -> fun () -> x
[%%expect.type {|
val nest :
  'a @ [< 'm & global] -> unit @ 'n -> unit @ 'o -> unit @ 'p -> 'a @ [> 'm]
|}]

let foo (x @ portable) =
  use_portable (nest x () () ())
[%%expect.type {|
val foo : 'a @ [< global portable] -> unit @ [> dynamic]
|}]

let foo (x @ nonportable) =
  use_portable (nest x () () ())
[%%expect.error {|
Line 2, characters 15-32:
2 |   use_portable (nest x () () ())
                   ^^^^^^^^^^^^^^^^^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]
