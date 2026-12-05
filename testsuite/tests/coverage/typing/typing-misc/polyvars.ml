(* TEST
 oxpect;
*)

(* From testsuite/tests/typing-misc/polyvars.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

(* PR#6787 *)
let revapply x f = f x
[%%expect.type {|
val revapply : 'a -> ('a -> 'b) -> 'b
|}]

let f x (g : [< `Foo]) =
  let y = `Bar x, g in
  revapply y (fun ((`Bar i), _) -> i)
[%%expect.type {|
val f : 'a -> ([< `Foo ] -> 'a) @ local
|}]
(* f : 'a -> [< `Foo ] -> 'a *)
;;

(* PR#6124 *)
let f : ([`A | `B ] as 'a) -> [> 'a] -> unit = fun x (y : [> 'a]) -> ()
[%%expect.error {|
File "_", line 1, characters 61-63:
Error:    The type 'a does not expand to a polymorphic variant type
Hint: Did you mean `a?
|}]
let f (x : [`A | `B] as 'a) (y : [> 'a]) = ()
[%%expect.error {|
File "_", line 1, characters 36-38:
Error:    The type 'a does not expand to a polymorphic variant type
Hint: Did you mean `a?
|}]

(* CR reisenberg: This test is disabled. It only barely works in `main`
   anyway, as evidenced by https://github.com/ocaml/ocaml/issues/13369
(* PR#5927 *)
type 'a foo = 'a constraint 'a = [< `Tag of & int];;

*)

(* PR#7704 *)
type t = private [> `A of string ]
[%%expect.type {|
type t = private [> `A of string ]
|}];;
function (`A x : t) -> x
[%%expect.warn {|
File "_", line 1, characters 0-24:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: `<some private tag>
|}];;

let f = function `AnyOtherTag, _ -> 1 | _, (`AnyOtherTag|`AnyOtherTag') -> 2
[%%expect.warn {|
File "_", line 1, characters 8-76:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched:
    (`AnyOtherTag', `AnyOtherTag'')
|}]
[%%expect.type {|
val f : [> `AnyOtherTag ] * [> `AnyOtherTag | `AnyOtherTag' ] -> int
|}]

let x:(([`A] as 'a)* ([`B] as 'a)) = [`A]
[%%expect.error {|
File "_", line 1, characters 31-32:
Error: This alias is bound to type [ `B ] but is used as an instance of type
         [ `A ]
       These two variant types have no intersection
|}]

type t = private [< `A]
[%%expect.type {|
type t = private [< `A ]
|}]
let f: t -> [ `A ] = fun x -> x
[%%expect.error {|
File "_", line 1, characters 30-31:
Error: The value x has type t but an expression was expected of type [ `A ]
       The first variant type is private, it may not allow the tag(s) `A
|}]

(* PR 10762 *)
type a = int
[%%expect.type {|
type a = int
|}]
type t = [ `A of a ]
[%%expect.type {|
type t = [ `A of a ]
|}]
let inspect: [< t ] -> unit = function
  | `A 0 -> ()
  | `A _ -> ()
[%%expect.type {|
val inspect : [< `A of a & int ] -> unit
|}]

(** Inconsistent type *)

let f (x:[<`X of & int & float]) = (x:[`X])
[%%expect.error {|
File "_", line 1, characters 36-37:
Error: The value x has type [< `X of & int & float ]
       but an expression was expected of type [ `X ]
       Types for tag `X are incompatible
|}]

(** Missing tag correctly attributed *)
type rt = [ `A | `B of string | `R of rt ]
[%%expect.type {|
type rt = [ `A | `B of string | `R of rt ]
|}]
let rec f = function `A -> 0 | `B s -> int_of_string s | `R x -> f x
[%%expect.type {|
val f : ([< `A | `B of string | `R of 'a ] as 'a) -> int
|}]

let g (x:[`A | `R of rt]) = f x
[%%expect.error {|
File "_", line 1, characters 30-31:
Error: The value x has type [ `A | `R of rt ]
       but an expression was expected of type [< `A | `R of 'a ] as 'a
       Type rt = [ `A | `B of string | `R of rt ] is not compatible with type
         [< `A | `R of 'a ] as 'a
       The second variant type does not allow tag(s) `B
|}]
