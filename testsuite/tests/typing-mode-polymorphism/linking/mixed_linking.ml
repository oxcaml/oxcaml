(* TEST
 readonly_files = "lib.ml";
 setup-ocamlc.byte-build-env;
 flags += "-extension mode_polymorphism_alpha";
 module = "lib.ml";
 ocamlc.byte;
 flags += " -no-extension mode_polymorphism_alpha -I ocamlc.byte \
   ocamlc.byte/lib.cmo";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

let x = Lib.id 42
[%%expect.type {|
val x : int
|}]

let y = Lib.apply (fun n -> n + 1) 41
[%%expect.type {|
val y : int
|}]

let f = Lib.id
let z = f 42
[%%expect.type {|
val f : 'a -> 'a
val z : int
|}]
