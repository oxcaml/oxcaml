(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing -extension layout_poly_alpha";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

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

let fst ~label1 ~label2 = label1
[%%expect.type {|
val fst : label1:'a @ [< 'm & global] -> label2:'b @ 'n -> 'a @ [> 'm]
|}]

let () =
  let (x @ uncontended) = "uncontended" in
  let f = fst ~label1:x in
  use_uncontended (f ~label2:())

let () =
  let (x @ uncontended) = "uncontended" in
  let f = fst ~label2:() in
  use_uncontended (f ~label1:x)

let () =
  let (x @ global) = "global" in
  let y = fst ~label1:x ~label2:() in
  use_global y

let () =
  let (x @ local) = "local" in
  let y = fst ~label1:x ~label2:() in
  use_global y
[%%expect.error {|
Line 18, characters 22-23:
18 |   let y = fst ~label1:x ~label2:() in
                           ^
Error: This value is "local" but is expected to be "global".
|}]

let () =
  let (x @ global) = "global" in
  let y = fst ~label2:() ~label2:x in
  use_global y

let () =
  let (x @ local) = "local" in
  let y = fst ~label2:() ~label2:x in
  use_global y
[%%expect.error {|
Line 9, characters 13-14:
9 |   use_global y
                 ^
Error: This value is "local" but is expected to be "global".
|}]

let snd ~label1 ~label2 = label2
[%%expect.type {|
val snd : label1:'a @ [< global] -> label2:'b @ [< 'm] -> 'b @ [> 'm]
|}]

let () =
  let (x @ uncontended) = "uncontended" in
  let f = snd ~label2:x in
  use_uncontended (f ~label1:())

let foo = fst ~label2:()
[%%expect.type {|
val foo : label1:'a @ [< 'm & global] -> 'a @ [> 'm]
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

let () =
  let label2 = "global" in
  let foo = fst ~label2 in
  use_global foo

let foo = fun x -> fst ~label1:x
[%%expect.type {|
val foo :
  'a @ [< 'm & global] ->
  (label2:'b @ 'n -> 'a @ [> 'm]) @ [> close('m) | dynamic]
|}]

let foo ?label1 x = x
[%%expect.type {|
val foo :
  ('a : any) 'b. ?label1:'a @ [< global] -> 'b @ [< 'm] -> 'b @ [> 'm]
|}]

let () =
  let (x @ global) = "global" in
  let y = foo x in
  use_global y

let () =
  let (x @ local) = "local" in
  let y = foo x in
  use_global y
[%%expect.error {|
Line 9, characters 13-14:
9 |   use_global y
                 ^
Error: This value is "local" but is expected to be "global".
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

let () =
  let (x @ local) = "local" in
  let y = foo x in
  use_global y
[%%expect.error {|
Line 8, characters 14-15:
8 |   let y = foo x in
                  ^
Error: This value is "local" but is expected to be "global".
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

let bar (x @ uncontended) =
  let f = foo x in
  let y = f ~label1:() in
  use_portable y
[%%expect.type {|
val bar : 'a @ [< global portable uncontended] -> unit @ [> dynamic]
|}]
