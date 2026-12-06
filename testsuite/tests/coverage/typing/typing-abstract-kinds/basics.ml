(* TEST
   flags = "-no-ikinds";
   oxpect;
*)

(* From testsuite/tests/typing-abstract-kinds/basics.ml (expect test) as it was
   before Leo White (AI)'s tests: the items of it that reach code that no other
   test in stage 1 reaches, converted to oxpect. *)

(* Here the [(type : X.k)] only occurs nested inside the manifest, not in the
   kind of [t] itself, so nondep must erase it from the manifest. *)

type ('a : any) box : value
[%%expect.type {|
type ('a : any) box
|}]

module G2 (X : sig kind_ k end) = struct
  type t = (type : X.k) box
end
[%%expect.type {|
module G2 :
  functor (X : sig kind_ k end) -> sig type t = (type : X.k) box end
|}]
