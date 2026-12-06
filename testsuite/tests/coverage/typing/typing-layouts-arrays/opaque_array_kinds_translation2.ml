(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-arrays/opaque_array_kinds.ml: items of it
   whose translation oxpect reaches only when no later item fails in translation
   (oxpect translates the items of a file last to first, and stops at the first
   error), converted to oxpect. *)

(* Array primitives used on a type that isn't visibly an array type: the
   operation then needs the element type to be a value, and can't work
   without an element type. (The cases of [array_type_kind_errors.ml], which
   this harness doesn't run.) *)

type ('a : any mod separable) t
[%%expect.type {|
type ('a : any separable) t
|}]

external unsafe_get : ('a : any mod separable). 'a t -> int -> 'a
  = "%array_unsafe_get"
[@@layout_poly]
[%%expect.type {|
external unsafe_get : ('a : any separable). 'a t -> int -> 'a
  = "%array_unsafe_get" [@@layout_poly]
|}]

let f a i : string = unsafe_get a i
[%%expect.type {|
val f : string t -> int -> string
|}]
