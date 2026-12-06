(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/quotes_splices/coercion.ml, an expect test. *)

#syntax quotations on

(* Coercions go through quoted, spliced and evaluated types. (Quotes are only
   type-checked, in [module type of], so that no code using them is
   compiled.) *)

(* CR-someday: the row variable of the quoted variant is weak, although [f] is
   a function. *)
let f x = (x :> <[ [`A | `B] ]> expr)
[%%expect.type {|
val f : <[[< `A | `B ] as '_weak1]> expr -> <[[ `A | `B ]]> expr
|}]


let f x = (x :> <[ int ]> expr)
[%%expect.type {|
val f : <[int]> expr -> <[int]> expr
|}]


(* CR-someday: the row variable of the quoted variant is weak, although [f] is
   a function. *)
let f x = (x :> <[ [`A | `B] ]> eval)
[%%expect.type {|
val f : <[[< `A | `B ] as '_weak2]> eval -> [ `A | `B ]
|}]


let f x = (x :> <[ int ]> eval)
[%%expect.type {|
val f : int -> int
|}]


module type S = module type of struct
  let f () = <[ fun x -> (x :> $([`A | `B])) ]>
  let g () = <[ fun x -> (x :> $(int)) ]>
  let h () = <[ fun x -> (x : $([`A]) :> $([`A | `B])) ]>
end
[%%expect.type {|
module type S =
  sig
    val f : unit -> <[$([< `A | `B ]) -> $([ `A | `B ])]> expr @@ stateless
    val g : unit -> <[$(int) -> $(int)]> expr @@ stateless
    val h : unit -> <[$([ `A ]) -> $([ `A | `B ])]> expr @@ stateless
  end
|}]

