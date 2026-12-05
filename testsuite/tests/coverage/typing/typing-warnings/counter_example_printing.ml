(* TEST
 flags = "-extension-universe alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-warnings/counter_example_printing.ml, an expect test. *)

(* Counter-examples of non-exhaustive matches are printed as patterns, in the
   syntax of the source. Each example below is the first value not matched:
   for constants, the smallest one not listed (or the next letter, for
   characters). *)

let f = function 'a' -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 'b'
|}]
[%%expect.type {|
val f : char -> int @@ stateless
|}]


let f = function #'a' -> 1
[%%expect.warn {|
File "_", line 1, characters 8-26:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #'b'
|}]
[%%expect.type {|
val f : char# -> int @@ stateless
|}]


let f = function 0l -> 1
[%%expect.warn {|
File "_", line 1, characters 8-24:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 1l
|}]
[%%expect.type {|
val f : int32 -> int @@ stateless
|}]


let f = function 0L -> 1
[%%expect.warn {|
File "_", line 1, characters 8-24:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 1L
|}]
[%%expect.type {|
val f : int64 -> int @@ stateless
|}]


let f = function 0n -> 1
[%%expect.warn {|
File "_", line 1, characters 8-24:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: 1n
|}]
[%%expect.type {|
val f : nativeint -> int @@ stateless
|}]


let f = function #0m -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1m
|}]
[%%expect.type {|
val f : int# -> int @@ stateless
|}]


let f = function #0s -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1s
|}]
[%%expect.type {|
val f : int8# -> int @@ stateless
|}]


let f = function #0S -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1S
|}]
[%%expect.type {|
val f : int16# -> int @@ stateless
|}]


let f = function #0l -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1l
|}]
[%%expect.type {|
val f : int32_u -> int @@ stateless
|}]


let f = function #0L -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1L
|}]
[%%expect.type {|
val f : int64_u -> int @@ stateless
|}]


let f = function #0n -> 1
[%%expect.warn {|
File "_", line 1, characters 8-25:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1n
|}]
[%%expect.type {|
val f : nativeint_u -> int @@ stateless
|}]


let f = function #0.0 -> 1
[%%expect.warn {|
File "_", line 1, characters 8-26:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: #1.
|}]
[%%expect.type {|
val f : float# -> int @@ stateless
|}]


(* float32 literals can't be matched, but a counter-example can contain one
   from another clause before the error is reported. *)
(* CR-someday: the boxed float32 literal is printed without its suffix: it
   should be [(1.0s, false)]. The error has no location. *)
(* Moved to counter_example_printing_float32.ml: the error has no location in an item, so oxpect can't record it. *)

(* Moved to counter_example_printing_float32_unboxed.ml: the error has no location in an item, so oxpect can't record it. *)

let f = function [] -> 0 | [] :: _ -> 1
[%%expect.warn {|
File "_", line 1, characters 8-39:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (_::_)::_
|}]
[%%expect.type {|
val f : ('a : any). 'a list list -> int @@ stateless
|}]


let f = function [] | [_] -> 0
[%%expect.warn {|
File "_", line 1, characters 8-30:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: _::_::_
|}]
[%%expect.type {|
val f : 'a list -> int @@ stateless
|}]


type p = P of int * int
[%%expect.type {|
type p = P of int * int
|}]
let f = function [] -> 0 | P (0, _) :: _ -> 1
[%%expect.warn {|
File "_", line 1, characters 8-45:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: P (1, _)::_
|}]
[%%expect.type {|
val f : p list -> int @@ stateless
|}]


(* Arrays and immutable arrays, including empty ones. *)
let f = function [| |] -> 0
[%%expect.warn {|
File "_", line 1, characters 8-27:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: [| _ |]
|}]
[%%expect.type {|
val f : 'a array -> int @@ stateless
|}]


let f = function [| _ |] -> 0
[%%expect.warn {|
File "_", line 1, characters 8-29:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: [|  |]
|}]
[%%expect.type {|
val f : 'a array -> int @@ stateless
|}]


let f = function [: :] -> 0
[%%expect.warn {|
File "_", line 1, characters 8-27:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: [: _ :]
|}]
[%%expect.type {|
val f : 'a iarray -> int @@ stateless
|}]


(* Labeled tuples. *)
let f = function ~a:0, ~b:_ -> 1
[%%expect.warn {|
File "_", line 1, characters 8-32:
Warning 8 [partial-match]: this pattern-matching is not exhaustive.
  Here is an example of a case that is not matched: (~a:1, ~b:_)
|}]
[%%expect.type {|
val f : (a:int * b:'a) -> int
|}]

