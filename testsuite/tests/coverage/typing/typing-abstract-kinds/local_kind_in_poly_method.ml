(* TEST
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-abstract-kinds/local_kind_in_poly_method.ml, an expect test. *)

(* A kind defined in a functor's argument can appear in the kind of a
   universally quantified variable of a method type. When the functor is
   applied to a structure, the argument has no name outside the result's
   signature, so the kind is replaced by its definition, [value]. *)
module F (X : sig kind_ k = value end) = struct
  type t = < m : ('a : X.k). 'a -> 'a >
end
[%%expect.type {|
module F :
  functor (X : sig kind_ k = value end) ->
    sig type t = < m : 'a. 'a -> 'a > end
|}]
module N = F (struct kind_ k = value end)
[%%expect.type {|
module N : sig type t = < m : 'a. 'a -> 'a > end
|}]


(* CR-someday: here the kind [M.k] of a local module escapes its scope in
   the type of [f]: it should be replaced by its definition, [immediate], or
   be an error. *)
let f () =
  let module M = struct kind_ k = immediate end in
  (object method m : ('a : M.k). 'a -> 'a = fun x -> x end)
[%%expect.type {|
val f : unit -> < m : ('a : immediate). 'a -> 'a >
|}]

