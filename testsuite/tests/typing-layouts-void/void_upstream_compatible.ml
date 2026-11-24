(* TEST
   flags = "-extension-universe upstream_compatible";
   expect;
*)

type t : void

external void_id : t -> t = "%identity"
[%%expect{|
type t : void
external void_id : t -> t = "%identity"
|}]

external void_id : t -> t = "%identity" [@@unboxed]
[%%expect{|
Line 1, characters 19-20:
1 | external void_id : t -> t = "%identity" [@@unboxed]
                       ^
Error: Don't know how to unbox this type.
       Only "float", "int8", "int16", "int32", "int64", "nativeint", vector primitives, and
       the corresponding unboxed types can be marked unboxed.
|}]

external[@layout_poly] poly_id : ('a : any). 'a -> 'a = "%identity"
let void_id (x : t) = poly_id x
[%%expect{|
external poly_id : ('a : any). 'a -> 'a = "%identity" [@@layout_poly]
val void_id : t -> t = <fun>
|}]

(* An external with an argument of layout [void addressable] is accepted and
   printed like one with a [void] argument *)
type r = #{ t : t }

external void_id : r -> r = "%identity"
[%%expect{|
type r = #{ t : t; }
Line 3, characters 19-20:
3 | external void_id : r -> r = "%identity"
                       ^
Warning 187 [incompatible-with-upstream]: External declaration here is not upstream compatible.
  The only types with non-value layouts allowed are
  float#, int32_u, int64_u, and nativeint_u. Unknown type with layout
  void addressable encountered.

Line 3, characters 24-25:
3 | external void_id : r -> r = "%identity"
                            ^
Warning 187 [incompatible-with-upstream]: External declaration here is not upstream compatible.
  The only types with non-value layouts allowed are
  float#, int32_u, int64_u, and nativeint_u. Unknown type with layout
  void addressable encountered.

external void_id : r -> r = "%identity" [@@unboxed]
|}]
