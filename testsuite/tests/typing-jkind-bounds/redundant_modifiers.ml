(* TEST
    flags = "-extension mode_alpha -extension layout_poly_alpha -no-ikinds";
    oxpect;
*)

(* This file tests the behavior of redundant or conflicting modifiers.

   Unlike modalities, multiple modifiers on the same axis are an error rather
   than a warning. Warning 211 is triggered by a modifier that has no effect.
*)

(**************************************************************************)
(* Part 1: Two modifiers on the same axis *)
(**************************************************************************)

type t : value mod portable nonportable
[%%expect.error {|
File "_", line 1, characters 28-39:
Error: The portability axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod contended uncontended
[%%expect.error {|
File "_", line 1, characters 29-40:
Error: The contention axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod portable shareable
[%%expect.error {|
File "_", line 1, characters 28-37:
Error: The portability axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod static static
[%%expect.error {|
File "_", line 1, characters 26-32:
Error: The staticity axis has already been specified.
|}]
[%%expect.type {|
|}]

(**************************************************************************)
(* Part 2: Modifiers that match the default bounds *)
(**************************************************************************)

type t : value mod local
[%%expect.warn {|
File "_", line 1, characters 19-24:
Warning 211 [redundant-modifier]: This modifier is redundant
  because local is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t
|}]

type t : value mod unique
[%%expect.warn {|
File "_", line 1, characters 19-25:
Warning 211 [redundant-modifier]: This modifier is redundant
  because unique is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t
|}]

type t : value mod uncontended
[%%expect.warn {|
File "_", line 1, characters 19-30:
Warning 211 [redundant-modifier]: This modifier is redundant
  because uncontended is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t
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

type t : value mod static
[%%expect.warn {|
File "_", line 1, characters 19-25:
Warning 211 [redundant-modifier]: This modifier is redundant
  because static is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t
|}]

(**************************************************************************)
(* Part 3: Implied modifiers, in either order *)
(**************************************************************************)

type t : value mod global aliased
[%%expect.warn {|
File "_", line 1, characters 26-33:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by global.
|}]
[%%expect.type {|
type t : value mod global
|}]

type t : value mod aliased global
[%%expect.warn {|
File "_", line 1, characters 19-26:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by global.
|}]
[%%expect.type {|
type t : value mod global
|}]

type t : value mod stateless portable
[%%expect.warn {|
File "_", line 1, characters 29-37:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by stateless.
|}]
[%%expect.type {|
type t : value mod stateless
|}]

type t : value mod portable stateless
[%%expect.warn {|
File "_", line 1, characters 19-27:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by stateless.
|}]
[%%expect.type {|
type t : value mod stateless
|}]

type t : value mod immutable contended
[%%expect.warn {|
File "_", line 1, characters 29-38:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by immutable.
|}]
[%%expect.type {|
type t : value mod immutable
|}]

type t : value mod contended immutable
[%%expect.warn {|
File "_", line 1, characters 19-28:
Warning 211 [redundant-modifier]: This modifier is redundant
  because it is implied by immutable.
|}]
[%%expect.type {|
type t : value mod immutable
|}]

(**************************************************************************)
(* Part 4: Conflicting modifiers, in either order *)
(**************************************************************************)

type t : value mod global unique
[%%expect.error {|
File "_", line 1, characters 19-32:
Error: The modifier global can't be used together with unique
|}]
[%%expect.type {|
|}]

type t : value mod unique global
[%%expect.error {|
File "_", line 1, characters 19-32:
Error: The modifier global can't be used together with unique
|}]
[%%expect.type {|
|}]

(**************************************************************************)
(* Part 5: [everything] *)
(**************************************************************************)

type t : value mod everything
[%%expect.type {|
type t : value mod everything
|}]

(* [everything] conflicts with modal modifiers on either side. *)

type t : value mod everything portable
[%%expect.error {|
File "_", line 1, characters 30-38:
Error: The portability axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod portable everything
[%%expect.error {|
File "_", line 1, characters 28-38:
Error: The portability axis has already been specified.
|}]
[%%expect.type {|
|}]

(* ... and with externality modifiers. *)

type t : value mod everything external_
[%%expect.error {|
File "_", line 1, characters 30-39:
Error: The externality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod external_ everything
[%%expect.error {|
File "_", line 1, characters 29-39:
Error: The externality axis has already been specified.
|}]
[%%expect.type {|
|}]

type t : value mod everything everything
[%%expect.error {|
File "_", line 1, characters 30-40:
Error: The externality axis has already been specified.
|}]
[%%expect.type {|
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

type t : value mod static everything
[%%expect.warn {|
File "_", line 1, characters 19-25:
Warning 211 [redundant-modifier]: This modifier is redundant
  because static is the default bound on its axis, so it has no effect.
|}]
[%%expect.type {|
type t : value mod everything
|}]

(* [everything] does not conflict with nullability or separability. *)

type t : value mod everything non_float
[%%expect.type {|
type t : (value mod everything) non_float
|}]

(**************************************************************************)
(* Part 6: Nonmodal modifiers *)
(**************************************************************************)

type t : value mod external_ external64
[%%expect.error {|
File "_", line 1, characters 29-39:
Error: The externality axis has already been specified.
|}]
[%%expect.type {|
|}]

(**************************************************************************)
(* Part 7: Kind abbreviations and abstract kinds *)
(**************************************************************************)

(* The redundancy check runs on the modifier list alone and does not consult
   the base kind, so modifiers that are redundant with the bounds of a
   built-in abbreviation, a user-defined abbreviation, or an abstract kind
   are not reported. *)

type t : immutable_data mod portable
[%%expect.type {|
type t : immutable_data
|}]

type t : immutable_data mod contended
[%%expect.type {|
type t : immutable_data
|}]

kind_ portable_value = value mod portable

type t : portable_value mod portable
[%%expect.type {|
type t : value mod portable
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
