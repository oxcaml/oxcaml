(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/subtyping.ml, an expect test. *)

#syntax quotations on

(* Coercions go under quotes, splices and evals: a quoted object type with
   more methods is a subtype of one with fewer. *)

let f (x : <[ < m : int > ]> expr) = (x : <[ < m : int > ]> expr :> <[ < > ]> expr)
[%%expect.type {|
val f : <[< m : int >]> expr -> <[<  >]> expr
|}]


let f (x : <[ < m : int > ]> eval) =
  (x : <[ < m : int > ]> eval :> <[ < > ]> eval)
[%%expect.type {|
val f : < m : int > -> <  >
|}]


(* Under splices, the spliced types are type variables here: the coercion
   unifies them. [module type of] only type-checks the quotation. *)
module type T = module type of struct
  let f () = <[ fun (x : $('a)) -> (x : $('a) :> $('b)) ]>
end
[%%expect.type {|
module type T = sig val f : unit -> <[$('b) -> $('b)]> expr @@ stateless end
|}]

