(* TEST
 flags = "-extension layouts_beta";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-layouts-block-indices/index_modalities.ml, an expect test. *)

(* Block indices can't point to elements with modalities other than the
   identity. *)
type 'a global = { global : 'a @@ global }
[%%expect.type {|
type 'a global = { global : 'a @@ global; }
|}]
let bad () = (.global)
[%%expect.error {|
File "_", line 1, characters 13-22:
Error: Block indices do not yet support non-default modalities. In particular,
       immutable elements must have the identity modality, but this is aliased.
|}]

