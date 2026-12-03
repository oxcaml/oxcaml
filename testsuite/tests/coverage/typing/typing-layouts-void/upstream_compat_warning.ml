(* TEST
 flags = "-extension-universe upstream_compatible";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-void/upstream_compat_warning.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type void : void mod everything
[%%expect.type {|
type void : void mod everything
|}]

type t = A of void [@immediate_all_void_constructor]
[%%expect.warn {|
File "_", line 1, characters 0-52:
Warning 187 [incompatible-with-upstream]: This variant is immediate
  because all its constructors have all-void arguments,
  but after erasure for upstream compatibility, void is no longer zero-width,
  so it won't be immediate.
|}]
[%%expect.type {|
type t = A of void [@immediate_all_void_constructor]
|}]
