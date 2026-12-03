(* TEST
 flags = "-extension-universe upstream_compatible";
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/erasable_annot_externals.ml, an expect test. *)

(* The C functions of the externals are an existing function of the runtime,
   [caml_obj_dup], rather than made-up names: oxpect links the test, and
   including an external in a module refers to its C function. *)

(* Upstream OCaml only lets a few named types with non-value layouts appear in
   externals, so other non-value types are warned about: unboxed products and
   type variables. *)
(* CR-someday: the declaration is printed with [@@unboxed], which is rejected
   on unboxed products. *)
external f : #(int * int) -> #(int * int) = "%identity"
[%%expect.warn {|
File "_", line 1, characters 13-25:
Warning 187 [incompatible-with-upstream]: External declaration here is not upstream compatible.
  The only types with non-value layouts allowed are
  float#, int32_u, int64_u, and nativeint_u. Unknown type with layout
  value & value encountered.
File "_", line 1, characters 29-41:
Warning 187 [incompatible-with-upstream]: External declaration here is not upstream compatible.
  The only types with non-value layouts allowed are
  float#, int32_u, int64_u, and nativeint_u. Unknown type with layout
  value & value encountered.
|}]
[%%expect.type {|
external f : #(int * int) -> #(int * int) = "%identity" [@@unboxed]
|}]


external f : ('a : float64). ('a [@unboxed]) -> unit = "f" "caml_obj_dup"
[%%expect.warn {|
File "_", line 1, characters 30-32:
Warning 187 [incompatible-with-upstream]: External declaration here is not upstream compatible.
  The only types with non-value layouts allowed are
  float#, int32_u, int64_u, and nativeint_u. Unknown type with layout
  float64 encountered.
|}]
[%%expect.type {|
external f : ('a : float64). ('a [@unboxed]) -> unit = "f" "caml_obj_dup"
|}]

