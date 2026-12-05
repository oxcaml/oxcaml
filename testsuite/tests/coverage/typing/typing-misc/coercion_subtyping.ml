(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s later tests:
   testsuite/tests/typing-misc/coercion_subtyping.ml (expect test): the items of
   it that reach code that no other test in stage 1 reaches, converted to
   oxpect. *)

module type R = sig type 'a r = private [> `A of 'a] end
[%%expect.type {|
module type R = sig type !'a r = private [> `A of 'a ] end
|}]
module F (X : R) = struct
  type 'a s = 'a X.r
  let f x = (x : < m : int; n : int > X.r :> < m : int > s)
  let g x = (x : < m : int > X.r :> < m : int; n : int > s)
  let h x = (x : < m : int; n : int > s :> [> `A of < m : int > ])
end
[%%expect.error {|
File "_", line 2, characters 12-59:
Error: Type < m : int; n : int > X.r is not a subtype of
         < m : int > s = < m : int > X.r
       The second object type has no method n
|}]
