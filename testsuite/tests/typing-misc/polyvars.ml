(* TEST
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ab = [ `A | `B ];;
let f (x : [`A]) = match x with #ab -> 1;;
[%%expect.error {|
Line 1, characters 32-35:
1 | let f (x : [`A]) = match x with #ab -> 1;;
                                    ^^^
Error: This pattern matches values of type "[? `A | `B ]"
       but a pattern was expected which matches values of type "[ `A ]"
       The second variant type does not allow tag(s) "`B"
|}]
[%%expect.type {|
|}];;
let f x = ignore (match x with #ab -> 1); ignore (x : [`A]);;
[%%expect.type {|
|}];;
let f x = ignore (match x with `A|`B -> 1); ignore (x : [`A]);;
[%%expect.type {|
|}];;

let f (x : [< `A | `B]) = match x with `A | `B | `C -> 0;; (* warn *)
[%%expect.type {|
|}];;
let f (x : [`A | `B]) = match x with `A | `B | `C -> 0;; (* fail *)
[%%expect.error {|
Line 1, characters 47-49:
1 | let f (x : [`A | `B]) = match x with `A | `B | `C -> 0;; (* fail *)
                                                   ^^
Error: This pattern matches values of type "[? `C ]"
       but a pattern was expected which matches values of type "[ `A | `B ]"
       The second variant type does not allow tag(s) "`C"
|}]
[%%expect.type {|
|}];;

(* imported from in poly.ml *)
type t = A | B;;
function `A,_ -> 1 | _,A -> 2 | _,B -> 3;;
function `A,_ -> 1 | _,(A|B) -> 2;;
function Some `A, _ -> 1 | Some _, A -> 2 | None, A -> 3 | _, B -> 4;;
function Some `A, A -> 1 | Some `A, B -> 1
       | Some _, A -> 2  | None, A -> 3 | _, B -> 4;;
function A, `A -> 1 | A, `B -> 2 | B, _ -> 3;;
function `A, A -> 1 | `B, A -> 2 | _, B -> 3;;
function (`A|`B), _ -> 0 | _,(`A|`B) -> 1
[%%expect.warn {|
Line 1, characters 0-41:
1 | function (`A|`B), _ -> 0 | _,(`A|`B) -> 1
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    "(`AnyOtherTag, `AnyOtherTag)"
|}];;
function `B,1 -> 1 | _,1 -> 2
[%%expect.warn {|
Line 1, characters 0-29:
1 | function `B,1 -> 1 | _,1 -> 2
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(_, 0)"
|}];;
function 1,`B -> 1 | 1,_ -> 2;;
[%%expect.warn {|
Line 1, characters 0-29:
1 | function 1,`B -> 1 | 1,_ -> 2;;
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "(0, _)"
|}]
[%%expect.type {|
|}];;

(* PR#6787 *)
let revapply x f = f x;;

let f x (g : [< `Foo]) =
  let y = `Bar x, g in
  revapply y (fun ((`Bar i), _) -> i);;
(* f : 'a -> [< `Foo ] -> 'a *)
[%%expect.type {|
|}];;

(* PR#6124 *)
let f : ([`A | `B ] as 'a) -> [> 'a] -> unit = fun x (y : [> 'a]) -> ()
[%%expect.error {|
Line 1, characters 61-63:
1 | let f : ([`A | `B ] as 'a) -> [> 'a] -> unit = fun x (y : [> 'a]) -> ()
                                                                 ^^
Error:    The type "'a" does not expand to a polymorphic variant type
Hint: Did you mean "`a"?
|}];;
let f (x : [`A | `B] as 'a) (y : [> 'a]) = ();;
[%%expect.error {|
Line 1, characters 36-38:
1 | let f (x : [`A | `B] as 'a) (y : [> 'a]) = ();;
                                        ^^
Error:    The type "'a" does not expand to a polymorphic variant type
Hint: Did you mean "`a"?
|}]
[%%expect.type {|
|}]

(* CR reisenberg: This test is disabled. It only barely works in `main`
   anyway, as evidenced by https://github.com/ocaml/ocaml/issues/13369
(* PR#5927 *)
type 'a foo = 'a constraint 'a = [< `Tag of & int];;
[%%expect{|
type 'a foo = 'a constraint 'a = [< `Tag of & int ]
|}]
*)

(* PR#7704 *)
type t = private [> `A of string ];;
function (`A x : t) -> x;;
[%%expect.warn {|
Line 1, characters 0-24:
1 | function (`A x : t) -> x;;
    ^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: "`<some private tag>"
|}]
[%%expect.type {|
|}]

let f = function `AnyOtherTag, _ -> 1 | _, (`AnyOtherTag|`AnyOtherTag') -> 2;;
[%%expect.warn {|
Line 1, characters 8-76:
1 | let f = function `AnyOtherTag, _ -> 1 | _, (`AnyOtherTag|`AnyOtherTag') -> 2;;
            ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    "(`AnyOtherTag', `AnyOtherTag'')"
|}]
[%%expect.type {|
|}]

let x:(([`A] as 'a)* ([`B] as 'a)) = [`A]
[%%expect.error {|
Line 1, characters 31-32:
1 | let x:(([`A] as 'a)* ([`B] as 'a)) = [`A]
                                   ^
Error: This alias is bound to type "[ `B ]" but is used as an instance of type
         "[ `A ]"
       These two variant types have no intersection
|}]
[%%expect.type {|
|}]

type t = private [< `A]
let f: t -> [ `A ] = fun x -> x
[%%expect.error {|
Line 1, characters 30-31:
1 | let f: t -> [ `A ] = fun x -> x
                                  ^
Error: The value "x" has type "t" but an expression was expected of type "[ `A ]"
       The first variant type is private, it may not allow the tag(s) "`A"
|}]
[%%expect.type {|
|}]


(** Check that the non-regularity error message is robust to permutation *)

type ('a,'b,'c,'d,'e) a = [ `A of ('d,'a,'e,'c,'b) b ]
and  ('a,'b,'c,'d,'e) b = [ `B of ('c,'d,'e,'a,'b) c ]
and  ('a,'b,'c,'d,'e) c = [ `C of ('a,'b,'c,'d,'e) a ]
[%%expect.error {|
Line 1, characters 0-54:
1 | type ('a,'b,'c,'d,'e) a = [ `A of ('d,'a,'e,'c,'b) b ]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: This recursive type is not regular.
       The type constructor "a" is defined as
         type "('a, 'b, 'c, 'd, 'e) a"
       but it is used as
         "('e, 'c, 'b, 'd, 'a) a"
       after the following expansion(s):
         "[ `A of ('d, 'a, 'e, 'c, 'b) b ]" contains "('d, 'a, 'e, 'c, 'b) b",
         "('d, 'a, 'e, 'c, 'b) b" = "[ `B of ('e, 'c, 'b, 'd, 'a) c ]",
         "[ `B of ('e, 'c, 'b, 'd, 'a) c ]" contains "('e, 'c, 'b, 'd, 'a) c",
         "('e, 'c, 'b, 'd, 'a) c" = "[ `C of ('e, 'c, 'b, 'd, 'a) a ]",
         "[ `C of ('e, 'c, 'b, 'd, 'a) a ]" contains "('e, 'c, 'b, 'd, 'a) a"
       All uses need to match the definition for the recursive type to be regular.
|}]
[%%expect.type {|
|}]

(* PR 10762 *)
type a = int
type t = [ `A of a ]
let inspect: [< t ] -> unit = function
  | `A 0 -> ()
  | `A _ -> ()
[%%expect.type {|
|}]

(** Error messages with weakly polymorphic row variables *)
let x = !(ref (function `X -> () | _ -> ()))
[%%expect.type {|
|}]

let x = let rec x = `X (`Y (fun y -> x = y)) in !(ref x)
[%%expect.error {|
Line 1, characters 4-5:
1 | let x = let rec x = `X (`Y (fun y -> x = y)) in !(ref x)
        ^
Error: The type of this expression,
       "[> `X of [> `Y of '_weak1 -> bool ] as '_weak2 ] as '_weak1",
       contains the non-generalizable type variable(s): "'_weak1", "'_weak2".
       (see manual section 6.1.2)
|}]
[%%expect.type {|
|}]

(** Code coverage for [unify_row_field] errors *)

(** Arity mismatch *)

let f (x:[`X of int]) = (x:[`X])
[%%expect.error {|
Line 1, characters 25-26:
1 | let f (x:[`X of int]) = (x:[`X])
                             ^
Error: The value "x" has type "[ `X of int ]"
       but an expression was expected of type "[ `X ]"
       Types for tag "`X" are incompatible
|}]
[%%expect.type {|
|}]


let f (x:[`X of int]) = (x:[<`X of & int])
[%%expect.error {|
Line 1, characters 25-26:
1 | let f (x:[`X of int]) = (x:[<`X of & int])
                             ^
Error: The value "x" has type "[ `X of int ]"
       but an expression was expected of type "[< `X of & int ]"
       Types for tag "`X" are incompatible
|}]
[%%expect.type {|
|}]

(** Inconsistent type *)

let f (x:[<`X of & int & float]) = (x:[`X])
[%%expect.error {|
Line 1, characters 36-37:
1 | let f (x:[<`X of & int & float]) = (x:[`X])
                                        ^
Error: The value "x" has type "[< `X of & int & float ]"
       but an expression was expected of type "[ `X ]"
       Types for tag "`X" are incompatible
|}]
[%%expect.type {|
|}]


(** Missing tag correctly attributed *)
type rt = [ `A | `B of string | `R of rt ]
let rec f = function `A -> 0 | `B s -> int_of_string s | `R x -> f x

let g (x:[`A | `R of rt]) = f x
[%%expect.error {|
Line 1, characters 30-31:
1 | let g (x:[`A | `R of rt]) = f x
                                  ^
Error: The value "x" has type "[ `A | `R of rt ]"
       but an expression was expected of type "[< `A | `R of 'a ] as 'a"
       Type "rt" = "[ `A | `B of string | `R of rt ]" is not compatible with type
         "[< `A | `R of 'a ] as 'a"
       The second variant type does not allow tag(s) "`B"
|}]
[%%expect.type {|
|}]


(** [subtype_row] errors *)

(* #13706 *)
let f x = (x : [ `Foo of int ] :> [ `Foo | `Bar ])
[%%expect.error {|
Line 1, characters 10-50:
1 | let f x = (x : [ `Foo of int ] :> [ `Foo | `Bar ])
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "[ `Foo of int ]" is not a subtype of "[ `Bar | `Foo ]"
       Types for tag "`Foo" are incompatible
|}]
[%%expect.type {|
|}]

let f x = (x : [ `Foo of int ] list :> [ `Foo | `Bar ] list)
[%%expect.error {|
Line 1, characters 10-60:
1 | let f x = (x : [ `Foo of int ] list :> [ `Foo | `Bar ] list)
              ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Type "[ `Foo of int ] list" is not a subtype of "[ `Bar | `Foo ] list"
       Type "[ `Foo of int ]" is not a subtype of "[ `Bar | `Foo ]"
       Types for tag "`Foo" are incompatible
|}]
[%%expect.type {|
|}]
