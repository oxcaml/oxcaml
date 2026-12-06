(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-misc/fragile_literal_patterns.ml, an expect test. *)

(* A literal pattern anywhere inside the argument of a constructor marked
   [@warn_on_literal_pattern] is fragile. *)

exception E of string array [@ocaml.warn_on_literal_pattern]
[%%expect.type {|
exception E of string array
|}]
type r = { s : string }
[%%expect.type {|
type r = { s : string; }
|}]
exception F of r [@ocaml.warn_on_literal_pattern]
[%%expect.type {|
exception F of r
|}]
exception G of string [@ocaml.warn_on_literal_pattern]
[%%expect.type {|
exception G of string
|}]


let f = function E [| "a" |] -> 1 | _ -> 0
[%%expect.warn {|
File "_", line 1, characters 19-28:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|
val f : exn -> int
|}]


let f = function F { s = "a" } -> 1 | _ -> 0
[%%expect.warn {|
File "_", line 1, characters 19-30:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|
val f : exn -> int
|}]


let f = function G ("a" | "b") -> 1 | _ -> 0
[%%expect.warn {|
File "_", line 1, characters 19-30:
Warning 52 [fragile-literal-pattern]: Code should not depend on the actual
  values of this constructor's arguments.
  They are only for information and may change in future versions.
  (see manual section 13.5.3)
|}]
[%%expect.type {|
val f : exn -> int
|}]

