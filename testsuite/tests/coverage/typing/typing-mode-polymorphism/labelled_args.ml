(* TEST
 flags += "-extension mode_polymorphism_alpha -extension mode_polymorphism_printing -extension layout_poly_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-mode-polymorphism/labelled_args.ml (expect test): the items of it that reach code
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


let fst ~label1 ~label2 = label1
[%%expect.type {|
val fst : label1:'a @ [< 'm & global] -> label2:'b @ 'n -> 'a @ [> 'm]
|}]


let () =
  let (x @ uncontended) = "uncontended" in
  let f = fst ~label2:() in
  use_uncontended (f ~label1:x)
[%%expect.type {|

|}]


let foo x ?label1 = x
[%%expect.type {|
val foo :
  'a ('b : any). 'a @ [< 'm & global] -> ?label1:'b @ 'n -> 'a @ [> 'm]
|}]


let bar (x @ uncontended) =
  let f = foo x in
  let y = f ~label1:() in
  use_portable y
[%%expect.type {|
val bar : 'a @ [< global portable uncontended] -> unit @ [> dynamic]
|}]

