(* TEST
 readonly_files = "fallback_a.ml deep_unboxing_b.ml";
 setup-ocamlc.opt-build-env;
 module = "fallback_a.ml";
 ocamlc.opt;
 module = "deep_unboxing_b.ml";
 ocamlc.opt;
 script = "rm -f fallback_a.cmi";
 script;
 flags += " -I ocamlc.opt";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-missing-cmi/deep_unboxing.ml, an expect test. *)



(* Compiling code that uses types that unbox, in more steps than the compiler
   follows, to a type whose .cmi file is missing: the compiler stops unboxing
   at that type, whose definition it can't find. All these types are values
   (as [Fallback_a.t] is [int]), so all these definitions should be accepted,
   with conservative representations. *)

(* CR-someday: the compiler fails to compute the representation of a value of
   the type, and rejects an array of it. *)
let f (x : Deep_unboxing_b.deep) = x
[%%expect.type {|
val f : Deep_unboxing_b.deep -> Deep_unboxing_b.deep
|}]


let g (x : Deep_unboxing_b.deep) = [| x |]
[%%expect.type {|
val g : Deep_unboxing_b.deep -> Deep_unboxing_b.deep array
|}]


(* CR-someday: the same, for a value of the type in an unboxed product. *)
let set (x : Deep_unboxing_b.pr) = x.pd <- x.pd
[%%expect.error {|
File "_", line 1, characters 43-47:
Error: Non-value detected in [value_kind].
       Please report this error to the Jane Street compilers team.
       Could not find cmi for: #(Deep_unboxing_b.deep * float#)
|}]
[%%expect.type {|
val set : Deep_unboxing_b.pr -> unit
|}]


(* A lazy value of an identifier of the type. *)
module F (X : sig val v : Deep_unboxing_b.deep end) = struct
  let l = lazy X.v
end
[%%expect.type {|
module F :
  functor (X : sig val v : Deep_unboxing_b.deep end) ->
    sig val l : Deep_unboxing_b.deep lazy_t end
|}]


(* Records with fields of these types. *)
let h (x : Deep_unboxing_b.r) = x
[%%expect.type {|
val h : Deep_unboxing_b.r -> Deep_unboxing_b.r
|}]


let j (x : Deep_unboxing_b.m) = x
[%%expect.type {|
val j : Deep_unboxing_b.m -> Deep_unboxing_b.m
|}]


(* A record with a field whose layout can't be computed without the missing
   .cmi file. *)
let i (x : Deep_unboxing_b.ar) = x
[%%expect.type {|
val i : Deep_unboxing_b.ar -> Deep_unboxing_b.ar
|}]

