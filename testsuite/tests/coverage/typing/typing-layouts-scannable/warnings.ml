(* TEST
 flags = "-extension layouts_alpha";
 flags += " -w -53";
 oxpect;
*)

(* From testsuite/tests/typing-layouts-scannable/warnings.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : value non_pointerrrrr
[%%expect.error {|
File "_", line 1, characters 15-30:
Error: Unknown kind modifier non_pointerrrrr
|}]

type t : value non_pointer = int [@@immediate]
[%%expect.error {|
File "_", line 1, characters 0-46:
Error: A type declaration's layout can be given at most once.
       This declaration has an layout annotation (value non_pointer) and a layout attribute ([@@immediate]).
|}]

type t : value_or_null maybe_null maybe_separable
[%%expect.warn {|
File "_", line 1, characters 23-33:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value_or_null.
File "_", line 1, characters 34-49:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value_or_null maybe_null.
|}]
[%%expect.type {|
type t : value_or_null
|}]

type t : void non_pointer
[%%expect.warn {|
File "_", line 1, characters 14-25:
Warning 184 [ignored-kind-modifier]: The kind modifier non_pointer has no effect on the kind void.
|}]
[%%expect.type {|
type t : void
|}]

(* Scannable axes can be written on arbitrary kinds, not just abbreviations.
   Products are not scannable, so they get the ignored-kind-modifier warning. *)
type t : (value & value) non_pointer
[%%expect.warn {|
File "_", line 1, characters 25-36:
Warning 184 [ignored-kind-modifier]: The kind modifier non_pointer has no effect on the kind value & value.
|}]
[%%expect.type {|
type t : value & value
|}]
