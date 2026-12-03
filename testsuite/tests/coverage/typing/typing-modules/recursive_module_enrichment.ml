(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-modules/recursive_module_enrichment.ml, an expect test. *)

(* The types of recursive modules are enriched with the manifests of their
   types, including those of submodules and of the unboxed versions of
   records. *)

module rec A : sig
  type r = { x : int; y : string }
  module B : sig type t module C : sig type u end end
  val f : r -> B.t -> int
end = struct
  type r = { x : int; y : string }
  module B = struct type t = int module C = struct type u = int end end
  let f r b = r.x + b
end
[%%expect.type {|
module rec A :
  sig
    type r = { x : int; y : string; }
    module B : sig type t module C : sig type u end end
    val f : r -> B.t -> int
  end
|}]


let f (r : A.r#) = r.#x
[%%expect.type {|
val f : A.r# -> int
|}]

