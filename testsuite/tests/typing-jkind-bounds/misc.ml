(* TEST
 flags = "-no-ikinds -w -181";
 oxpect;
*)
[@@@oxpect.stop_after "lambda"]

type ('a : immutable_data) t
type 'a u = 'a t
[%%expect.type {|
|}]

type ('a : immutable_data) t
type ('a : value) u = 'a t
[%%expect.type {|
|}]

type ('a : immutable_data) t
type 'a u = ('a * int) t
[%%expect.error {|
Line 1, characters 13-21:
1 | type 'a u = ('a * int) t
                 ^^^^^^^^
Error: This type "'a * int" should be an instance of type "('b : immutable_data)"
       The kind of 'a * int is immutable_data with 'a
         because it's a tuple type.
       But the kind of 'a * int must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-28.
|}]
[%%expect.type {|
|}]

(* Function types *)
type t : immutable_data = int -> int
[%%expect.error {|
Line 1, characters 0-36:
1 | type t : immutable_data = int -> int
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: The kind of type "int -> int" is value non_float mod aliased immutable
         because it's a function type.
       But the kind of type "int -> int" must be a subkind of immutable_data
         because of the definition of t at line 1, characters 0-36.
|}]
[%%expect.type {|
|}]

type t : value mod contended
external f : unit -> t @ contended = "%identity"
let _ : unit -> t = f
(* CR layouts v2.8: This should be accepted. *)
[%%expect.error {|
Line 1, characters 20-21:
1 | let _ : unit -> t = f
                        ^
Error: The value "f" has type "unit -> t @ contended"
       but an expression was expected of type "unit -> t"
|}]
[%%expect.type {|
|}]

type t : value mod contended portable = { bar : exn * bool option * int option * t }
[%%expect.error {|
Line 1, characters 0-84:
1 | type t : value mod contended portable = { bar : exn * bool option * int option * t }
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Error: Illegal shadowing of included type "t/2" by "t/3".
Line 1, characters 0-28:
1 | type t : value mod contended
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  Type "t/2" came from this include.
Line 1, characters 0-48:
1 | external f : unit -> t @ contended = "%identity"
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
  The value "f" has no valid type if "t/2" is shadowed.
|}]
type q : value mod contended portable = { foo : t }
[%%expect.type {|
|}]

type ('a : any) t : value mod contended =
  { foo : ('b : any). 'b -> int }
[%%expect.type {|
|}]

type 'witness wrap : value mod portable with 'witness =
  { dummy : 'witness }

module Make_nonportable (A : sig
  type comparator_witness

  val comparator : comparator_witness wrap
end) = struct
  type comparator_witness = A.comparator_witness

  let comparator = A.comparator
end

module A = struct
  type comparator_witness : value mod portable
  let comparator : comparator_witness wrap = Obj.magic ()
end

module B : sig
  type comparator_witness : value mod portable

  val comparator : comparator_witness wrap @@ portable
end = struct
  include Make_nonportable (A)
end

[%%expect.type {|
|}]

module Id(A : sig type t : value end) : sig type t : value = A.t end = struct
  type t = A.t
end

module M = struct
  type t : value mod portable
end

module S : sig type t : value mod portable end = Id(M)
[%%expect.type {|
|}]

(* Example from Ben Peters *)

type 'a t : value mod portable with 'a @@ portable
type t2 = A of int | B of t2 t
type t3 : value mod portable = A of int | B of t2 t
type t4 : value mod portable = t2
[%%expect.type {|
|}]
