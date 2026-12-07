(* TEST
 flags = "-extension-universe upstream_compatible";
 oxpect;
*)
[@@@oxpect.stop_after "typing"]

type void : void mod everything
[%%expect.type {|

type void : void mod everything
|}]

type t = A of void [@immediate_all_void_constructor]
[%%expect.warn {|
Line 1, characters 0-52:
1 | type t = A of void [@immediate_all_void_constructor]
    ^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^
Warning 187 [incompatible-with-upstream]: This variant is immediate
  because all its constructors have all-void arguments,
  but after erasure for upstream compatibility, void is no longer zero-width,
  so it won't be immediate.
|}]
[%%expect.type {|
type t = A of void [@immediate_all_void_constructor]
|}]

(* Multiple constructors, all void *)
type t2 =
  | A of void [@immediate_all_void_constructor]
  | B of void * void [@immediate_all_void_constructor]
  | C of #(void * void) [@immediate_all_void_constructor]
[%%expect.warn {|
Lines 1-4, characters 0-57:
1 | type t2 =
2 |   | A of void [@immediate_all_void_constructor]
3 |   | B of void * void [@immediate_all_void_constructor]
4 |   | C of #(void * void) [@immediate_all_void_constructor]
Warning 187 [incompatible-with-upstream]: This variant is immediate
  because all its constructors have all-void arguments,
  but after erasure for upstream compatibility, void is no longer zero-width,
  so it won't be immediate.
|}]
[%%expect.type {|
type t2 =
    A of void [@immediate_all_void_constructor]
  | B of void * void [@immediate_all_void_constructor]
  | C of #(void * void) [@immediate_all_void_constructor]
|}]

(* Mixed - should not warn *)
type t3 = A of void [@immediate_all_void_constructor] | B of int
[%%expect.type {|
type t3 = A of void [@immediate_all_void_constructor] | B of int
|}]

(* No args - should not warn *)
type t4 = A | B | C
[%%expect.type {|
type t4 = A | B | C
|}]
