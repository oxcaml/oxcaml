(* TEST
 flags = "-extension runtime_metaprogramming";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/quotation/typing/eval/variance_under_eval_and_box.ml, an expect test. *)

#syntax quotations on

(* The variance of a parameter that occurs under [eval] or [box] once a
   constraint has been reduced. Both are covariant, so a covariant
   parameter is accepted and a contravariant one is rejected. *)

(* Unifying ['c -> 'd] with the reduced [eval] makes ['c] be ['a eval]. *)
type +'a t = 'c constraint 'c -> 'd = <[$('a) -> $('b)]> eval
[%%expect.type {|
type 'a t = 'a eval
|}]

type -'a t = 'c constraint 'c -> 'd = <[$('a) -> $('b)]> eval
[%%expect.error {|
File "_", line 1, characters 0-61:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be contravariant,
       but it is covariant.
|}]


(* Unifying [$('c)] with the expanded [$('e) box] makes ['c] be
   [<[$('e) box]>], with the box expanded. *)
type +'e t = 'c constraint <[ $('c) * int ]> = <[ $('e) box * int ]>
[%%expect.type {|
type 'e t = <[$('e) box]>
|}]

type -'e t = 'c constraint <[ $('c) * int ]> = <[ $('e) box * int ]>
[%%expect.error {|
File "_", line 1, characters 0-68:
Error: In this definition, expected parameter variances are not satisfied.
       The 1st type parameter was expected to be contravariant,
       but it is covariant.
|}]

