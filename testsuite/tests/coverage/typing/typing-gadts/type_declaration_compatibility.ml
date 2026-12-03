(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-gadts/type_declaration_compatibility.ml (expect test):
   the items of it that reach code that no other test in stage 1 reaches,
   converted to oxpect. *)

(* Compatibility of type declarations, checked when a GADT equation
   cannot be added: [A.t] and [A.t'] are distinct empty variants, so they
   are compatible exactly when their parameters are.  A locally abstract
   type is compatible with any type of an intersecting kind, unlike an
   abstract type of the current module. *)

module A = struct type _ t = | type _ t' = | type v = V end
[%%expect.type {|
module A : sig type _ t = | type _ t' = | type v = V end
|}]
type t = T
[%%expect.type {|
type t = T
|}]

let f (type a) (x : (t A.t, a A.t') Type.eq) = match x with Type.Equal -> ()
[%%expect.type {|
val f : (t A.t, 'a A.t') Type.eq -> unit
|}]
