(* TEST
 flags = "-extension layouts_beta -w -181-220";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts/hash_types.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type ('a : float64) t = { i : 'a ; j : 'a }
[%%expect.type {|
type ('a : float64) t = { i : 'a; j : 'a; }
|}]
type floatu_t : float64 & float64 = float# t#
[%%expect.type {|
type floatu_t = float# t#
|}]

(* But not float, mixed float/float#, or [@@unboxed] records *)
type r = { f : float ; f2 : float }
[%%expect.type {|
type r = { f : float; f2 : float; }
|}]
type bad = r#
[%%expect.error {|
File "_", line 1, characters 11-13:
Error: The type r has no unboxed version.
Hint: Float records don't get unboxed versions.
|}]

type r = { f : float ; f2 : float# } [@@flatten_floats]
[%%expect.type {|
type r = { f : float; f2 : float#; }
|}]
type bad = r#
[%%expect.error {|
File "_", line 1, characters 11-13:
Error: The type r has no unboxed version.
Hint: Records with [@@flatten_floats] don't get unboxed versions.
|}]

type r = { i : int } [@@unboxed]
[%%expect.type {|
type r = { i : int; } [@@unboxed]
|}]
type bad = r#
[%%expect.error {|
File "_", line 1, characters 11-13:
Error: The type r has no unboxed version.
Hint: [@@unboxed] records don't get unboxed versions.
|}]

(*******************************************)
(* Type recursion through unboxed versions *)
type t = string
and bad = t#
[%%expect.error {|
File "_", line 1, characters 0-12:
Error: The type t has no unboxed version.
|}]

module rec Bad1 : sig
  type t = Bad2.t#
end = struct
  type t = Bad2.t#
end
and Bad2 : sig
  type t = Bad1.t#
end = struct
  type t = Bad1.t#
end
[%%expect.error {|
File "_", line 1, characters 11-18:
Error: The type Bad2.t has no unboxed version.
|}]

type t = s and s = t = { x : int }
[%%expect.error {|
File "_", line 1, characters 0-10:
Error: The type abbreviation t is cyclic:
         t = s,
         s = t
|}]

(* Test subst when a decl's type_unboxed_version over-approximately [None]
   (regression test for the initial implementation of [Subst] *)
module type S = sig
  type t = float
  type s = t#
end
[%%expect.type {|
module type S = sig type t = float type s = t# end
|}]
type 'a t = 'b constraint 'a = < m : 'b >
[%%expect.type {|
type 'a t = 'b constraint 'a = < m : 'b >
|}]
module type T = S with type t := < m : float > t
[%%expect.error {|
File "_", line 1, characters 16-48:
Error: In this instantiated signature: The type t has no unboxed version.
|}]

module type S = sig
  type t := float
  type s := t#
  type u = s
end
[%%expect.type {|
module type S = sig type u = float# end
|}]

module Bad(M : S) = struct
  type bad = M.t_to_replace#
end
[%%expect.error {|
File "_", line 1, characters 13-28:
Error: Unbound type constructor M.t_to_replace
|}]

(* Unboxed arrays and iarrays, which are unrepresentable *)
type ('a : any) arr_u : any = 'a array#
[%%expect.type {|
type ('a : any separable) arr_u = 'a array#
|}]
