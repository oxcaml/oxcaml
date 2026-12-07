(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type +'a n = private int
type nil = private Nil_type
type (_,_) elt =
  | Elt_fine: 'nat n -> ('l,'nat * 'l) elt
  | Elt: 'nat n -> ('l,'nat -> 'l) elt
type _ t = Nil : nil t | Cons : ('x, 'fx) elt * 'x t -> 'fx t;;

let undetected: ('a -> 'b -> nil) t -> 'a n -> 'b n -> unit = fun sh i j ->
  let Cons(Elt dim, _) = sh in ()
;;
[%%expect.error {|
Line 11, characters 11-18:
11 |   let Cons(Elt dim, _) = sh in ()
                ^^^^^^^
Error: This pattern matches values of type "($x, 'a -> $x) elt"
       but a pattern was expected which matches values of type
         "($x, 'a -> $'b -> nil) elt"
       The type constructor "$'b" would escape its scope
       Hint: "$x" is an existential type bound by the constructor "Cons".
|}]
[%%expect.type {|

type +'a n = private int
type nil = private Nil_type
type (_, _) elt =
    Elt_fine : 'nat n -> ('l, 'nat * 'l) elt
  | Elt : 'nat n -> ('l, 'nat -> 'l) elt
type _ t = Nil : nil t | Cons : ('x, 'fx) elt * 'x t -> 'fx t
|}];;
