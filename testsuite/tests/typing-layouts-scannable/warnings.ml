(* TEST
 flags = "-extension layouts_alpha";
 oxpect;
*)

type t : value non_pointerrrrr
[%%expect.error {|
File "_", line 1, characters 15-30:
Error: Unknown kind modifier non_pointerrrrr
|}]
[%%expect.type {|
|}]

type t : non_pointer value
[%%expect.error {|
File "_", line 1, characters 9-20:
Error: Unbound kind non_pointer
|}]
[%%expect.type {|
|}]

type t : value non_pointer = int [@@immediate]
[%%expect.error {|
File "_", line 1, characters 0-46:
Error: A type declaration's layout can be given at most once.
       This declaration has an layout annotation (value non_pointer) and a layout attribute ([@@immediate]).
|}]
[%%expect.type {|
|}]

type t : value separable
[%%expect.warn {|
File "_", line 1, characters 15-24:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value.
|}]
[%%expect.type {|
type t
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

type t : immediate non_pointer
[%%expect.warn {|
File "_", line 1, characters 19-30:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind immediate.
|}]
[%%expect.type {|
type t : immediate
|}]

type t : value non_null maybe_null
[%%expect.warn {|
File "_", line 1, characters 15-23:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value.
File "_", line 1, characters 24-34:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_null.
|}]
[%%expect.type {|
type t
|}]

type t : value maybe_separable non_pointer
[%%expect.warn {|
File "_", line 1, characters 15-30:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value.
|}]
[%%expect.type {|
type t : value non_pointer
|}]

type t : value non_pointer separable
[%%expect.warn {|
File "_", line 1, characters 27-36:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer.
|}]
[%%expect.type {|
type t : value non_pointer
|}]

type t : value non_pointer non_pointer
[%%expect.warn {|
File "_", line 1, characters 27-38:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer.
|}]
[%%expect.type {|
type t : value non_pointer
|}]

type t : value non_pointer maybe_separable non_pointer
[%%expect.warn {|
File "_", line 1, characters 27-42:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer.
File "_", line 1, characters 43-54:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer maybe_separable.
|}]
[%%expect.type {|
type t : value non_pointer
|}]

type t : value non_pointer maybe_null non_pointer maybe_null
[%%expect.warn {|
File "_", line 1, characters 27-37:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer.
File "_", line 1, characters 38-49:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer maybe_null.
File "_", line 1, characters 50-60:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer maybe_null non_pointer.
|}]
[%%expect.type {|
type t : value non_pointer
|}]

type t : void non_pointer
[%%expect.warn {|
File "_", line 1, characters 14-25:
Warning 184 [ignored-kind-modifier]: The kind modifier non_pointer has no effect on the kind void.
|}]
[%%expect.type {|
type t : void
|}]

type t : void non_pointer non_null
[%%expect.warn {|
File "_", line 1, characters 14-25:
Warning 184 [ignored-kind-modifier]: The kind modifier non_pointer has no effect on the kind void.
File "_", line 1, characters 26-34:
Warning 184 [ignored-kind-modifier]: The kind modifier non_null has no effect on the kind void.
|}]
[%%expect.type {|
type t : void
|}]

type t : void non_pointer maybe_separable
[%%expect.warn {|
File "_", line 1, characters 14-25:
Warning 184 [ignored-kind-modifier]: The kind modifier non_pointer has no effect on the kind void.
File "_", line 1, characters 26-41:
Warning 184 [ignored-kind-modifier]: The kind modifier maybe_separable has no effect on the kind void.
|}]
[%%expect.type {|
type t : void
|}]

type t : void non_pointer & value non_pointer non_pointer mod global with int
[%%expect.warn {|
File "_", line 1, characters 14-25:
Warning 184 [ignored-kind-modifier]: The kind modifier non_pointer has no effect on the kind void.
File "_", line 1, characters 46-57:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer.
|}]
[%%expect.type {|
type t : void mod global & value non_pointer mod global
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

(* On a scannable kind the axis applies, with no warning. *)

type t : (value) non_pointer
[%%expect.type {|
type t : value non_pointer
|}]

(* Redundant axes still warn. *)

type t : (value) non_pointer non_pointer
[%%expect.warn {|
File "_", line 1, characters 29-40:
Warning 183 [redundant-kind-modifier]: This kind modifier, or a stronger one,
  is already implied by the kind value non_pointer.
|}]
[%%expect.type {|
type t : value non_pointer
|}]

(* Axes compose with [mod]. *)

type t : (value mod global) non_pointer
[%%expect.type {|
type t : value non_pointer mod global
|}]
