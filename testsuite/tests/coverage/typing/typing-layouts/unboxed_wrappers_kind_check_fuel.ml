(* TEST
   flags += " -w -53";
   oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts/unboxed_wrappers_kind_check_fuel.ml, an expect test. *)

(* Checking a kind looks through [@@unboxed] records one at a time, with a
   limit of 100 steps. [w]'s kind is [any] whatever its argument, so whether
   [float# w ... w] is a [float64] can only be found by looking through every
   [w]: with 3 that succeeds, with 105 the check gives up and fails. *)
type ('a : any) w = { x : 'a } [@@unboxed]
[%%expect.type {|
type ('a : any) w = { x : 'a; } [@@unboxed]
|}]
type ('a : float64) req
[%%expect.type {|
type ('a : float64) req
|}]
type shallow = float# w w w req
[%%expect.type {|
type shallow = float# w w w req
|}]


type deep = float# w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w req
[%%expect.error {|
File "_", line 1, characters 12-228:
Error: This type
         float# w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w
         w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w
         w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w w
         w w w w w w
       should be an instance of type ('a : float64)
       The layout of float# w w w w w w w w w w w w w w w w w w w w w w w w w
                     w w w w w w w w w w w w w w w w w w w w w w w w w w w w
                     w w w w w w w w w w w w w w w w w w w w w w w w w w w w
                     w w w w w w w w w w w w w w w w w w w w w w w w is any
         because of the definition of w at file "<phrase_0>", line 1, characters 0-42.
       But the layout of float# w w w w w w w w w w w w w w w w w w w w w w w
                         w w w w w w w w w w w w w w w w w w w w w w w w w w
                         w w w w w w w w w w w w w w w w w w w w w w w w w w
                         w w w w w w w w w w w w w w w w w w w w w w w w w w
                         w w w w must be a sublayout of float64
         because of the definition of req at file "<phrase_1>", line 1, characters 0-23.
|}]

