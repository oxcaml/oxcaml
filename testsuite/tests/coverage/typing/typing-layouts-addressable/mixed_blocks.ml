(* TEST
 flags += " -w -53";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-addressable/mixed_blocks.ml, an expect test. *)

(* Records and constructors can mix values with fields of addressable
   layouts. *)
type a : bits8 addressable
[%%expect.type {|
type a : bits8 addressable
|}]

type r = { x : a; y : int }
[%%expect.type {|
type r = { x : a; y : int; }
|}]


type v = A of a * int
[%%expect.type {|
type v = A of a * int
|}]


(* So can records of floats, which are then not flattened. *)
type f = { f : float; g : float#; h : a }
[%%expect.type {|
type f = { f : float; g : float#; h : a; }
|}]


(* An addressable [float64] field counts as a [float#] for
   [@@flatten_floats]. *)
type a64 : float64 addressable
[%%expect.type {|
type a64 : float64 addressable
|}]
type flat = { f : float; g : a64 } [@@flatten_floats]
[%%expect.type {|
type flat = { f : float; g : a64; }
|}]

