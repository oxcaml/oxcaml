(* TEST
 flags = "-extension-universe upstream_compatible";
 flags += " -principal";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/erasable_annot.ml (expect test), with
   -principal, as the expect tool also runs it: the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

;;

(* Inferring [f] to have an immediate type parameter is enough *)
module type S = sig
  type t [@@immediate]
end

let f (module _ : S with type t = 'a) (x : 'a) = x
;;

module type S = sig
  type t [@@immediate]
end
[%%expect.error {|
File "_", lines 1-2, characters 0-3:
Error: Illegal shadowing of included module type S/2 by S/1.
File "_", lines 1-2, characters 0-3:
  Module type S/2 came from this include.
File "_", line 1, characters 4-5:
  The value f has no valid type if S/2 is shadowed.
|}]
;;

(* Externals *)

external f_1 : int -> bool -> int64_u = "foo" "bar"
[%%expect.warn {|
File "_", line 1, characters 30-37:
Warning 187 [incompatible-with-upstream]: [@unboxed] attribute must be added
  to external declaration
  argument type with layout bits64 for upstream compatibility.
|}]
;;

external f_3 : (float#[@unboxed]) -> bool -> string  = "foo" "bar"

(* [@unpacked] is not upstream compatible *)
external f_unpacked : (#(int * bool) [@unpacked]) -> int = "foo" "bar"
[%%expect.warn {|
File "_", line 1, characters 23-36:
Warning 187 [incompatible-with-upstream]: [@unpacked] is not supported by upstream OCaml.
|}]
