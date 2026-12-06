(* TEST
 flags = "-extension layouts_alpha -extension layout_poly_alpha";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/any_in_module.ml (expect test): the items
   of it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

(* Any in modules: we support signatures whose values have types with
   unrepresentable layouts. We enforce representability when modules are
   constructed or accessed. *)

module type S = sig
  type t : any
  val x : t
  val y : int
end
[%%expect.type {|
module type S = sig type t : any val x : t val y : int end
|}]

module type Value_witness = sig
  type t : value
end
[%%expect.type {|
module type Value_witness = sig type t end
|}]

module F
    (V : Value_witness)
    (M : S with type t = V.t) = struct
  include M
end
[%%expect.type {|
module F :
  functor (V : Value_witness)
    (M : sig type t = V.t val x : t val y : int end) ->
    sig type t = V.t val x : t val y : int end
|}]
