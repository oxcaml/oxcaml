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

let id ~label1 = label1
[%%expect.type {|
val id : label1:'a @ [< 'm] -> 'a @ [> 'm]
|}]

let () =
  let (x @ uncontended) = "uncontended" in
  let y = id ~label1:x in
  use_uncontended y
[%%expect.type {|
|}]

let fst ~label1 ~label2 = label1
[%%expect.type {|
val fst : label1:'a @ [< 'm] -> label2:'b @ 'n -> 'a @ [> 'm]
|}]

let () =
  let (x @ uncontended) = "uncontended" in
  let f = fst ~label1:x in
  use_uncontended (f ~label2:())
[%%expect.type {|
|}]

let () =
  let (x @ uncontended) = "uncontended" in
  let f = fst ~label2:() in
  use_uncontended (f ~label1:x)
[%%expect.type {|
|}]

let () =
  let (x @ global) = "global" in
  let y = fst ~label1:x ~label2:() in
  use_global y
[%%expect.type {|
|}]

let () =
  let (x @ local) = "local" in
  let y = fst ~label1:x ~label2:() in
  use_global y
[%%expect.error {|
Line 4, characters 13-14:
4 |   use_global y
                 ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

let () =
  let (x @ global) = "global" in
  let y = fst ~label2:() ~label2:x in
  use_global y
[%%expect.type {|
|}]

let () =
  let (x @ local) = "local" in
  let y = fst ~label2:() ~label2:x in
  use_global y
[%%expect.error {|
Line 4, characters 13-14:
4 |   use_global y
                 ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

let snd ~label1 ~label2 = label2
[%%expect.type {|
val snd : label1:'a @ [< global] -> label2:'b @ [< 'm] -> 'b @ [> 'm]
|}]

let () =
  let (x @ uncontended) = "uncontended" in
  let f = snd ~label2:x in
  use_uncontended (f ~label1:())
[%%expect.type {|
|}]

let foo = fst ~label2:()
[%%expect.type {|
val foo : label1:'a @ [< 'm] -> 'a @ [> 'm]
|}]

(* partially applying a labelled function yield
the correct close-over behavior *)
(* [foo] closes over a local variable and should thus be local *)
let () =
  let (label2 @ local) = "local" in
  let foo = fst ~label2 in
  use_global foo
[%%expect.error {|
Line 4, characters 13-16:
4 |   use_global foo
                 ^^^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

let () =
  let label2 = "global" in
  let foo = fst ~label2 in
  use_global foo
[%%expect.type {|
|}]

let foo = fun x -> fst ~label1:x
[%%expect.error {|
Line 1, characters 19-32:
1 | let foo = fun x -> fst ~label1:x
                       ^^^^^^^^^^^^^
Error: This value is "local"
       but is expected to be "local" to the parent region or "global"
         because it is a function return value.
         Hint: Use exclave_ to return a local value.
Hint: This is a partial application
      Adding 1 more argument may make the value non-local
|}]
[%%expect.type {|
|}]

let foo ?label1 x = x
[%%expect.type {|
val foo : ('a : any) 'b. ?label1:'a @ 'm -> 'b @ [< 'n] -> 'b @ [> 'n]
|}]

let () =
  let (x @ global) = "global" in
  let y = foo x in
  use_global y
[%%expect.type {|
|}]

let () =
  let (x @ local) = "local" in
  let y = foo x in
  use_global y
[%%expect.error {|
Line 4, characters 13-14:
4 |   use_global y
                 ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.type {|
|}]

let foo x ?label1 = x
[%%expect.type {|
val foo :
  'a ('b : any). 'a @ [< 'm & global] -> ?label1:'b @ 'n -> 'a @ [> 'm]
|}]

let () =
  let (x @ global) = "global" in
  let y = foo x in
  use_global y
[%%expect.type {|
|}]

let () =
  let (x @ local) = "local" in
  let y = foo x in
  use_global y
[%%expect.error {|
Line 3, characters 14-15:
3 |   let y = foo x in
                  ^
Error: This value is "local" but is expected to be "global".
|}]
[%%expect.warn {|
Line 3, characters 6-7:
3 |   let y = foo x in
          ^
Warning 26 [unused-var]: unused variable "y".
|}]
[%%expect.type {|
|}]

let bar (x @ nonportable) =
  let f = foo x in
  use_portable f
[%%expect.error {|
Line 3, characters 15-16:
3 |   use_portable f
                   ^
Error: This value is "nonportable" but is expected to be "portable".
|}]
[%%expect.type {|
|}]

let bar (x @ uncontended) =
  let f = foo x in
  let y = f ~label1:() in
  use_portable y
[%%expect.type {|
val bar : 'a @ [< global portable uncontended] -> unit @ [> dynamic]
|}]
