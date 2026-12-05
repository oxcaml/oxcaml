(* TEST
   flags = "-extension-universe upstream_compatible";
   flags += " -w -53";
   oxpect;
*)

(* From testsuite/tests/typing-layouts-void/void_upstream_compatible.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : void
[%%expect.type {|
type t : void
|}]

external void_id : t -> t = "%identity"
[%%expect.type {|
external void_id : t -> t = "%identity"
|}]


external void_id : t -> t = "%identity" [@@unboxed]
[%%expect.error {|
File "_", line 1, characters 19-20:
Error: Don't know how to unbox this type.
       Only float, int8, int16, int32, int64, nativeint, vector primitives, and
       the corresponding unboxed types can be marked unboxed.
|}]


