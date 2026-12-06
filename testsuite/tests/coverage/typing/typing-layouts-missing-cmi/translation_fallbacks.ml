(* TEST
 flags = "-extension layouts_alpha";
 readonly_files = "fallback_a.ml fallback_b.ml";
 setup-ocamlc.opt-build-env;
 module = "fallback_a.ml";
 ocamlc.opt;
 module = "fallback_b.ml";
 ocamlc.opt;
 script = "rm -f fallback_a.cmi";
 script;
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-missing-cmi/translation_fallbacks.ml, an expect test. *)



(* Compiling code that uses types whose definitions are in a missing .cmi
   file: the compiler falls back to conservative representations. *)

(* Array kinds, and whether values are pointers. *)
let f (a : Fallback_b.alias array) = a.(0)
[%%expect.type {|
val f : Fallback_b.alias array -> Fallback_b.alias
|}]


let g (r : Fallback_b.alias ref) (x : Fallback_b.alias) = r := x
[%%expect.type {|
val g : Fallback_b.alias ref -> Fallback_b.alias -> unit
|}]


let h (a : Fallback_b.ub1 array) = a.(0)
[%%expect.type {|
val h : Fallback_b.ub1 array -> Fallback_b.ub1
|}]


(* Value kinds of records with unboxed fields. *)
let i (x : Fallback_b.wrap) = x
[%%expect.type {|
val i : Fallback_b.wrap -> Fallback_b.wrap
|}]


let j (x : Fallback_b.mixed) = x
[%%expect.type {|
val j : Fallback_b.mixed -> Fallback_b.mixed
|}]


let k (x : Fallback_b.mixed4) = x
[%%expect.type {|
val k : Fallback_b.mixed4 -> Fallback_b.mixed4
|}]


(* CR-someday: the representation of [Fallback_b.ubox] is computed from its
   definition, which has a single field, but its shape has the two fields of
   [Fallback_a.pair]. *)
(* Moved to translation_fallbacks_crash.ml: the compiler fails, which oxpect can't record as it compiles the test as one file. *)

let m (x : Fallback_b.wrap) : int = x.w
[%%expect.error {|
File "_", line 1, characters 36-39:
Error: The field access x.w has type Fallback_a.t
       but an expression was expected of type int
       Type Fallback_a.t is abstract because no corresponding cmi file
       was found in path.
|}]

