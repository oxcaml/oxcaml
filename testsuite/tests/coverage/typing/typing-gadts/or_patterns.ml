(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-gadts/or_patterns.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type _ t =
  | IntLit : int t
  | BoolLit : bool t
;;

let trivial_merged_annotated_under_array (type a) (t : a t array) =
  match t with
  | [| (IntLit | BoolLit); _ |] -> ()
  | [| _; _; (BoolLit | IntLit) |] -> ()
  | [| _; _; _; (BoolLit | IntLit) |]
  | [| _; _; _; (BoolLit | IntLit); _ |] -> ()
  | _ -> ()
;;

(* Making sure we don't break a frequent pattern of GADTs indexed by polymorphic
   variants, where or-patterns were already accepted under or-patterns. *)
type any = [ `A | `B | `C | `D | `E | `F ]

type voyel = [ `A | `E ]

type _ letter =
  | A : [< any > `A ] letter
  | B : [< any > `B ] letter
  | C : [< any > `C ] letter
  | D : [< any > `D ] letter
  | E : [< any > `E ] letter
  | F : [< any > `F ] letter

type _ cased =
  | Up : 'a letter -> ([< any ] as 'a) cased
  | Lo : 'a letter -> ([< any ] as 'a) cased

type gvoyel = voyel cased
type a = [ `A ] cased
;;

let gvoyel_of_a : a -> gvoyel = function
  | Up A | Lo A as a -> a
;;

(********************************************)
type t =
  | A : 'a -> t
  | B : 'a -> t
[%%expect.error {|
File "_", lines 1-2, characters 0-15:
Error: Illegal shadowing of included type t/2 by t/1.
File "_", lines 1-2, characters 0-20:
  Type t/2 came from this include.
File "_", line 1, characters 4-40:
  The value trivial_merged_annotated_under_array has no valid type
  if t/2 is shadowed.
|}]
;;

let f = function
  | A x
  | B x -> ignore x
[%%expect.error {|
File "_", line 1, characters 6-7:
Error: This pattern matches values of type $a
       The type constructor $a would escape its scope
       Hint: $a is an existential type bound by the constructor A.
|}]
;;
