(* TEST
 flags = "-extension include_functor";
 oxpect;
*)

(* From testsuite/tests/typing-modules/include_functor_native.ml: the items of
   it that reach code in typing/ that no other coverage test reaches,
   converted to oxpect. *)

(* Test 1: Basic usage in structs *)
module type S = sig
  type t
  val x : t
end

(* Test 5: Include functor in signature *)
module type T = sig
  type s
  val f : s -> bool
end

module type F5 = functor (X : S) -> T with type s = X.t

module type M5_sig = sig
  type t
  val x : t

  include functor F5
end
