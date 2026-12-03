(* TEST
 flags = "-kind-verbosity 2 -extension layouts_alpha";
 oxpect;
*)

(* Ported from Leo White (AI)'s coverage tests:
   testsuite/tests/typing-jkind-bounds/verbosity/verbosity2_box.ml, an expect test. *)

(* At verbosity 2, the scannable axes of a box are printed even when they are
   implied by its contents. *)

type t : bits8 box
[%%expect.type {|
type t
  : bits8 box non_pointer non_null
      mod external_
          local
          unforkable
          yielding
          once
          unique
          stateful
          read_write
          nonportable
          uncontended
          static
|}]

