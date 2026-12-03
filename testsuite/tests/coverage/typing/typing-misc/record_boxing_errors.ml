(* TEST
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/record_boxing_errors.ml, an expect test. *)

(* Boxed and unboxed record syntax must match the kind of record. *)

type ur = #{ ua : int }
[%%expect.type {|
type ur = #{ ua : int; }
|}]
type br = { ba : int }
[%%expect.type {|
type br = { ba : int; }
|}]


let f (x : ur) = match x with { ua } -> ua
[%%expect.error {|
File "_", line 1, characters 30-36:
Error: This boxed record pattern should be unboxed instead,
       the expected type is ur
|}]


let f (x : br) = match x with #{ ba } -> ba
[%%expect.error {|
File "_", line 1, characters 30-37:
Error: This unboxed record pattern should be boxed instead,
       the expected type is br
|}]


let f (x : br) = x.#ba
[%%expect.error {|
File "_", line 1, characters 17-18:
Error: This expression has type br,
       which is a boxed record rather than an unboxed one.
|}]


let f (x : ur) = x.ua
[%%expect.error {|
File "_", line 1, characters 17-18:
Error: This expression has type ur,
       which is an unboxed record rather than a boxed one.
|}]

