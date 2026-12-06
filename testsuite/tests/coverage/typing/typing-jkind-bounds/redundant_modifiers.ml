(* TEST
    flags = "-extension mode_alpha -extension layout_poly_alpha -no-ikinds";
    oxpect;
*)

(* From testsuite/tests/typing-jkind-bounds/redundant_modifiers.ml (expect test): the items of it that reach code
   that no other test in stage 1 reaches, converted to oxpect. *)

type t : value mod static static
[%%expect.error {|
File "_", line 1, characters 26-32:
Error: The staticity axis has already been specified.
|}]

type t : value mod internal
[%%expect.warn {|
File "_", line 1, characters 19-27:
Warning 211 [redundant-modifier]: This modifier is redundant
  because internal is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t
|}]

type t : value mod unique global
[%%expect.error {|
File "_", line 1, characters 19-32:
Error: The modifier global can't be used together with unique
|}]

type t : value mod portable everything
[%%expect.error {|
File "_", line 1, characters 28-38:
Error: The portability axis has already been specified.
|}]

(* ... and with externality modifiers. *)
type t : value mod everything external_
[%%expect.error {|
File "_", line 1, characters 30-39:
Error: The externality axis has already been specified.
|}]

type t : value mod external_ everything
[%%expect.error {|
File "_", line 1, characters 29-39:
Error: The externality axis has already been specified.
|}]

(* [everything] does not specify staticity, so [static] is allowed (but
   redundant) on either side. *)
type t : value mod everything static
[%%expect.warn {|
File "_", line 1, characters 30-36:
Warning 211 [redundant-modifier]: This modifier is redundant
  because static is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t : value mod everything
|}]

kind_ abstract

type t : abstract mod portable
[%%expect.type {|
type t : abstract mod portable
|}]

(* Scannable axes, by contrast, are checked against the base kind: a
   scannable modifier already implied by the kind triggers warning 183. *)
type t : immediate non_pointer
[%%expect.warn {|
File "_", line 1, characters 19-30:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind immediate.
|}]
[%%expect.type {|
type t : immediate
|}]
