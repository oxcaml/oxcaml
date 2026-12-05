(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* From testsuite/tests/quotation/typing/typing.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

#syntax quotations on

type 'a t3 = $'a -> $'a -> 'a expr
[%%expect.error {|
File "_", line 1, characters 13-16:
Error: Splices ($) are not allowed in the initial stage,
       as encountered at file "<phrase_0>", line 1, characters 13-16.
       Did you forget to insert a quotation?
|}]
;;

let foo3 (x: 'a) = <[fun (y : <['a]>) -> 1]>
[%%expect.error {|
File "_", line 1, characters 32-34:
Error: Type variable 'a is used inside 2 layers of quotation (<[ ... ]>),
       it already occurs outside any quotations.
       Hint: Consider using $($'a).
|}]
;;

type t4 = A | B
[%%expect.type {|
type t4 = A | B
|}];;

<[A]>
[%%expect.error {|
File "_", line 1, characters 2-3:
Error: Constructor A used at file "<phrase_3>", line 1, characters 2-3
       cannot be used in this context;
       A is not defined inside a quotation (<[ ... ]>).
Hint: Constructor A is defined outside any quotations.
|}];;
;;

(* Type algebra checks. *)
fun (x: 'a) -> (x: <[<[<[$($($'a))]>]>]>);;
;;

fun (x: <[<[<[$($($'a))]>]>]>) -> (x: 'a);;
;;

let x = <[ #("abc", #42L) ]>
[%%expect.type {|
val x : <[#(string * int64_u)]> expr
|}]
