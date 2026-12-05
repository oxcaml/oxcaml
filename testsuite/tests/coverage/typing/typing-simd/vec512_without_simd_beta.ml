(* TEST
 flags = "-extension-universe stable";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-simd/vec512_without_simd_beta.ml, an expect test. *)

(* Without the beta SIMD extension, the [vec512] and [mask] layouts can be
   given to abstract types, but values of these types can't be compiled. *)

(* CR-someday: the error is not reported, because printing it fails an
   assertion: the message only expects the layouts or the stable SIMD
   extension to be missing. *)
type t : vec512
[%%expect.type {|
type t : vec512
|}]
let f (x : t) = x
[%%expect.type {|
val f : t -> t
|}]


type m : mask
[%%expect.type {|
type m : mask
|}]
let g (x : m) = x
[%%expect.type {|
val g : m -> m
|}]

