(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

(* Injectivity *)

type (_, _) eq = Refl : ('a, 'a) eq

let magic : 'a 'b. 'a -> 'b =
  fun (type a b) (x : a) ->
    let module M =
      (functor (T : sig type 'a t end) ->
       struct
         let f (Refl : (a T.t, b T.t) eq) = (x :> b)
       end)
        (struct type 'a t = unit end)
    in M.f Refl
;;
[%%expect.error {|
Line 6, characters 44-52:
6 |          let f (Refl : (a T.t, b T.t) eq) = (x :> b)
                                                ^^^^^^^^
Error: Type "a" is not a subtype of "b"
|}]
[%%expect.type {|
|}];;

(* Variance and subtyping *)

type (_, +_) eq = Refl : ('a, 'a) eq
[%%expect.error {|
Line 1, characters 18-36:
1 | type (_, +_) eq = Refl : ('a, 'a) eq
                      ^^^^^^^^^^^^^^^^^^
Error: In this GADT constructor definition, the variance of the 2nd parameter
       cannot be checked, because the type variable "'a" appears
       in other parameters.
       In GADTS, covariant or contravariant type parameters must not depend
       on other parameters.
|}]

let magic : 'a 'b. 'a -> 'b =
  fun (type a) (type b) (x : a) ->
    let bad_proof (type a) =
      (Refl : (< m : a>, <m : a>) eq :> (<m : a>, < >) eq) in
    let downcast : type a. (a, < >) eq -> < > -> a =
      fun (type a) (Refl : (a, < >) eq) (s : < >) -> (s :> a) in
    (downcast bad_proof ((object method m = x end) :> < >)) # m
;;
[%%expect.error {|
Line 4, characters 6-58:
4 |       (Refl : (< m : a>, <m : a>) eq :> (<m : a>, < >) eq) in
          ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "(< m : a >, < m : a >) eq" is not a subtype of
         "(< m : a >, <  >) eq"
       The second object type has no method "m"
|}]
[%%expect.warn {|
Line 3, characters 8-17:
3 |     let bad_proof (type a) =
            ^^^^^^^^^
Warning 26 [unused-var]: unused variable "bad_proof".
|}]
[%%expect.type {|
|}];;

type (_, +_) eq2 = Neq : ('a, 'b) eq2 | Refl : ('a, 'a) eq2
;;
[%%expect.error {|
Line 1, characters 38-59:
1 | type (_, +_) eq2 = Neq : ('a, 'b) eq2 | Refl : ('a, 'a) eq2
                                          ^^^^^^^^^^^^^^^^^^^^^
Error: In this GADT constructor definition, the variance of the 2nd parameter
       cannot be checked, because the type variable "'a" appears
       in other parameters.
       In GADTS, covariant or contravariant type parameters must not depend
       on other parameters.
|}]
[%%expect.type {|
|}];;

type q
type (_, +_) eq3 = Refl : ('a, q) eq3
;;
[%%expect.error {|
Line 1, characters 19-37:
1 | type (_, +_) eq3 = Refl : ('a, q) eq3
                       ^^^^^^^^^^^^^^^^^^
Error: In this GADT constructor definition, the variance of the 2nd parameter
       cannot be checked, because it is instantiated to the type "q".
       Covariant or contravariant type parameters may only appear
       as type variables in GADT constructor definitions.
|}]
[%%expect.type {|
|}];;

type (_, +_) eq_ext = ..
type (_,_) eq_ext += Refl : ('a, 'a) eq_ext
;;
[%%expect.error {|
Line 1, characters 21-43:
1 | type (_,_) eq_ext += Refl : ('a, 'a) eq_ext
                         ^^^^^^^^^^^^^^^^^^^^^^
Error: In this GADT constructor definition, the variance of the 2nd parameter
       cannot be checked, because the type variable "'a" appears
       in other parameters.
       In GADTS, covariant or contravariant type parameters must not depend
       on other parameters.
|}]
[%%expect.type {|
|}];;

(* Record patterns *)

(* Record patterns *)

type _ t =
  | IntLit : int t
  | BoolLit : bool t

let check : type s . s t * s -> bool = function
  | BoolLit, false -> false
  | IntLit , 6 -> false
;;
[%%expect.warn {|
Lines 1-3, characters 39-23:
1 | .......................................function
2 |   | BoolLit, false -> false
3 |   | IntLit , 6 -> false
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(BoolLit, true)"
|}]
[%%expect.type {|
val check : 's t * 's -> bool
|}];;

type ('a, 'b) pair = { fst : 'a; snd : 'b }

let check : type s . (s t, s) pair -> bool = function
  | {fst = BoolLit; snd = false} -> false
  | {fst = IntLit ; snd =  6} -> false
;;
[%%expect.warn {|
Lines 1-3, characters 45-38:
1 | .............................................function
2 |   | {fst = BoolLit; snd = false} -> false
3 |   | {fst = IntLit ; snd =  6} -> false
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "{fst=BoolLit; snd=true}"
|}]
[%%expect.type {|
val check : ('s t, 's) pair -> bool
|}];;
