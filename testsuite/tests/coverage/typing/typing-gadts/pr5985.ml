(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/pr5985.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(*
module M = F (struct type 'a s = int end) ;;
let M.T x = M.T 3 in x = true;;
*)

(* Fix it using #-annotations *)
(*
module F (S : sig type #'a s end) = struct
  include S
  type _ t = T : 'a -> 'a s t
end;; (* syntax error *)
module M = F (struct type 'a s = int end) ;; (* fail *)
module M = F (struct type 'a s = new int end) ;; (* ok *)
let M.T x = M.T 3 in x = true;; (* fail *)
let M.T x = M.T 3 in x = 3;; (* ok *)
*)

(* Another version using OCaml 2.00 objects *)
module F(T:sig type 'a t end) = struct
  class ['a] c x =
    object constraint 'a = 'b T.t val x' : 'b = x method x = x' end
end
[%%expect.error {|
File "_", lines 1-2, characters 2-67:
Error: In the definition
         type 'a c = < x : 'b > constraint 'a = 'b T.t
       the type variable 'b cannot be deduced from the type parameters.
|}]
;;

(* For the above reason, we cannot allow the abstract declaration
   of s and the definition of t to be in the same module, as
   we could create the signature using [module type of ...] *)

(* Another problem with variance *)
(*
module M = struct type 'a t = 'a -> unit end;;
module F(X:sig type #'a t end) =
  struct type +'a s = S of 'b constraint 'a = 'b X.t end;; (* fail *)
module N = F(M);;
let o = N.S (object end);;
let N.S o' = (o :> <m : int> M.t N.s);; (* unsound! *)
*)

(* And yet another *)
type 'a q = Q
[%%expect.type {|
type 'a q = Q
|}]
type +'a t = 'b constraint 'a = 'b q
[%%expect.error {|
File "_", line 1, characters 0-36:
Error: In the definition
         type +'a t = 'b constraint 'a = 'b q
       the type variable 'b has a variance that
       cannot be deduced from the type parameters.
       It was expected to be unrestricted, but it is covariant.
|}]
;;
